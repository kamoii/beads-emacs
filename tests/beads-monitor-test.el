;;; beads-monitor-test.el --- Beads monitor tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'beads-monitor)

(ert-deftest beads-monitor-shares-and-releases-subscriptions ()
  "Subscriptions for a workspace share one monitor and can be released."
  (let ((beads-monitor--states (make-hash-table :test #'equal))
        (root (make-temp-file "beads-monitor" t))
        (starts 0) (polls 0))
    (unwind-protect
        (cl-letf (((symbol-function 'beads-workspace-root) (lambda (_) root))
                  ((symbol-function 'beads-monitor--start)
                   (lambda (state)
                     (cl-incf starts)
                     (setf (beads-monitor--state-retry state) 'pending)))
                  ((symbol-function 'beads-monitor--poll) (lambda (_) (cl-incf polls))))
          (let ((stop-a (beads-monitor-subscribe root #'ignore))
                (stop-b (beads-monitor-subscribe root #'ignore)))
            (should (= starts 1))
            (should (= polls 1))
            (should (= (hash-table-count beads-monitor--states) 1))
            (funcall stop-a)
            (should (= (hash-table-count beads-monitor--states) 1))
            (funcall stop-b)
            (should (= (hash-table-count beads-monitor--states) 0))))
      (delete-directory root t))))

(ert-deftest beads-monitor-fragmented-events-and-baseline ()
  "Partial lines are buffered, and baseline records only advance the cursor."
  (let* ((state (beads-monitor--make-state :seq 0 :baseline t))
         (process (make-pipe-process :name "beads-monitor-test" :buffer nil :noquery t))
         delivered)
    (unwind-protect
        (cl-letf (((symbol-function 'beads-monitor--notify)
                   (lambda (_state event) (push event delivered))))
          (process-put process 'beads-monitor-state state)
          (beads-monitor--filter process "{\"seq\":1,\"issue_")
          (should-not delivered)
          (beads-monitor--filter process "id\":\"a\"}\n")
          (should (= (beads-monitor--state-seq state) 1))
          (should-not delivered)
          (setf (beads-monitor--state-baseline state) nil)
          (beads-monitor--filter process "{\"seq\":2,\"issue_id\":\"b\"}\n")
          (should (equal (beads-object-get (car delivered) "issue_id") "b")))
      (delete-process process))))

(ert-deftest beads-monitor-delays-busy-subscriber ()
  "Notifications wait for the subscriber's existing bd request."
  (with-temp-buffer
    (let* ((process (make-pipe-process :name "beads-monitor-busy" :buffer nil :noquery t))
           (beads--active-process process)
           (state (beads-monitor--make-state))
           received
           (subscriber (vector 'token (current-buffer) (lambda (event) (setq received event)) nil nil nil)))
      (unwind-protect
          (progn
            (setf (beads-monitor--state-subscribers state) (list subscriber))
            (beads-monitor--notify state '(("issue_id" . "a")))
            (beads-monitor--deliver subscriber)
            (should-not received)
            (beads-monitor--notify state '(("issue_id" . "b")))
            (delete-process process)
            (beads-monitor--deliver subscriber)
            (should-not received)
            (should-not (aref subscriber 3)))
        (when (timerp (aref subscriber 5)) (cancel-timer (aref subscriber 5)))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest beads-monitor-real-bd-notifies-external-change ()
  "Follow a bd change in an independent workspace."
  (skip-unless (and (getenv "BEADS_BD_INTEGRATION") (executable-find "bd")))
  (let* ((root (make-temp-file "beads-monitor-bd" t))
         (default-directory root)
         (process-environment (copy-sequence process-environment))
         (beads-monitor--states (make-hash-table :test #'equal))
         (beads-br-executable "bd")
         (beads-database-file nil)
         (beads-monitor-poll-interval 60)
         stop events)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "dolt-config" root))
          (setenv "DOLT_ROOT_PATH" (expand-file-name "dolt-config" root))
          (setenv "BD_EVENTS_JOURNAL" "1")
          (with-temp-buffer
            (should (zerop (process-file "bd" nil t nil "init" "--prefix" "test"
                                         "--non-interactive" "--skip-agents" "--skip-hooks"))))
          (setq stop (beads-monitor-subscribe root (lambda (event) (push event events))))
          ;; Wait until the baseline has completed before issuing the external change.
          (let ((deadline (+ (float-time) 15)))
            (while (and (< (float-time) deadline)
                        (let ((state (gethash (beads-monitor--key root nil) beads-monitor--states)))
                          (or (not state) (beads-monitor--state-baseline state))))
              (accept-process-output nil 0.1))
            (should (< (float-time) deadline)))
          (with-temp-buffer
            (should (zerop (process-file "bd" nil t nil "create" "test event" "--json"))))
          (let ((deadline (+ (float-time) 15)))
            (while (and (< (float-time) deadline)
                        (not (seq-some (lambda (event)
                                         (equal (beads-object-get event "op") "create")) events)))
              (accept-process-output nil 0.1))
            (should (seq-some (lambda (event)
                                (equal (beads-object-get event "op") "create")) events))))
      (when stop (funcall stop))
      (delete-directory root t))))

(ert-deftest beads-monitor-real-bd-reports-journal-setting ()
  "実際のbdのジャーナル設定を非同期に確認する。"
  (skip-unless (and (getenv "BEADS_BD_INTEGRATION") (executable-find "bd")))
  (let* ((root (make-temp-file "beads-journal-check" t))
         (default-directory root)
         (process-environment (copy-sequence process-environment))
         (beads-monitor--states (make-hash-table :test #'equal))
         (beads-br-executable "bd")
         (beads-monitor-poll-interval 60)
         stop)
    (unwind-protect
        (progn
          (make-directory (expand-file-name "dolt-config" root))
          (setenv "DOLT_ROOT_PATH" (expand-file-name "dolt-config" root))
          (setenv "BD_EVENTS_JOURNAL" nil)
          (with-temp-buffer
            (should (zerop (process-file "bd" nil t nil "init" "--prefix" "test"
                                         "--non-interactive" "--skip-agents" "--skip-hooks"))))
          (setq stop (beads-monitor-subscribe root #'ignore))
          (let ((deadline (+ (float-time) 15)))
            (while (and (< (float-time) deadline)
                        (not (beads-monitor-journal-status root)))
              (accept-process-output nil 0.1))
            (should (eq (beads-monitor-journal-status root) 'disabled)))
          (setenv "BD_EVENTS_JOURNAL" "1")
          (beads-monitor--check-journal (gethash (beads-monitor--key root nil)
                                                  beads-monitor--states))
          (let ((deadline (+ (float-time) 15)))
            (while (and (< (float-time) deadline)
                        (not (eq (beads-monitor-journal-status root) 'enabled)))
              (accept-process-output nil 0.1))
            (should (eq (beads-monitor-journal-status root) 'enabled))))
      (when stop (funcall stop))
      (delete-directory root t))))

(provide 'beads-monitor-test)
;;; beads-monitor-test.el ends here
