;;; beads-monitor.el --- Beads change notifications -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Share a change stream among subscribers of the same workspace.

;;; Code:

(require 'cl-lib)
(require 'beads-core)

(defcustom beads-monitor-retry-delay 5
  "Seconds before reconnecting a failed event stream."
  :type 'number
  :group 'beads)

(defcustom beads-monitor-poll-interval 30
  "Seconds between workspace snapshot checks."
  :type 'number
  :group 'beads)

(cl-defstruct (beads-monitor--state (:constructor beads-monitor--make-state))
  workspace database executable subscribers process pending seq retry baseline snapshot snapshot-process snapshot-timer journal-status journal-process)

(defvar beads-monitor--states (make-hash-table :test #'equal)
  "Active monitors keyed by workspace and database arguments.")

(defun beads-monitor-journal-status (workspace)
  "Return the journal status for WORKSPACE, or nil when unknown."
  (let* ((root (let ((beads-workspace nil)) (beads-workspace-root workspace)))
         (state (gethash (beads-monitor--key root (beads--database-arguments root))
                         beads-monitor--states)))
    (when state (beads-monitor--state-journal-status state))))

(defun beads-monitor--check-journal (state)
  "Check the effective journal setting for STATE asynchronously."
  (unless (process-live-p (beads-monitor--state-journal-process state))
    (let ((buffer (generate-new-buffer " *Beads journal status*"))
          (errors (generate-new-buffer " *Beads journal errors*"))
          (default-directory (beads-monitor--state-workspace state)))
      (condition-case err
          (let ((process
                 (make-process
                  :name "beads-journal-status" :buffer buffer :stderr errors
                  :noquery t :connection-type 'pipe :coding 'utf-8-unix
                  :command (append (list (beads--resolve-executable
                                          (beads-monitor--state-executable state)))
                                   (beads-monitor--state-database state)
                                   '("config" "get" "events-journal" "--json"))
                  :sentinel
                  (lambda (proc _event)
                    (when (memq (process-status proc) '(exit signal failed))
                      (when (and (= (process-exit-status proc) 0) (buffer-live-p buffer))
                        (let* ((data (condition-case nil
                                         (with-current-buffer buffer
                                           (goto-char (point-min))
                                           (json-parse-buffer :object-type 'alist))
                                       (error nil)))
                               (value (beads-object-get data 'value))
                               (status (cond ((member value '("true" "1" "yes" "on" t)) 'enabled)
                                             ((member value '("false" "0" "no" "off" :json-false)) 'disabled))))
                          (unless (eq status (beads-monitor--state-journal-status state))
                            (setf (beads-monitor--state-journal-status state) status)
                            (beads-monitor--notify state nil))))
                      (when (buffer-live-p buffer) (kill-buffer buffer))
                      (when (buffer-live-p errors) (kill-buffer errors))
                      (setf (beads-monitor--state-journal-process state) nil))))))
            (setf (beads-monitor--state-journal-process state) process))
        (error (kill-buffer buffer) (kill-buffer errors)
               (message "Beads journal check failed: %s" (error-message-string err)))))))

(defun beads-monitor--key (workspace database)
  "Return the monitor key for WORKSPACE and DATABASE arguments."
  (cons (file-name-as-directory (file-truename workspace)) database))

(defun beads-monitor--deliver (subscriber)
  "Deliver the pending notification to SUBSCRIBER when it is idle."
  (let ((buffer (aref subscriber 1)))
    (aset subscriber 5 nil)
    (when (and (buffer-live-p buffer) (aref subscriber 3))
      (if (with-current-buffer buffer
            (and (boundp 'beads--active-process)
                 (process-live-p beads--active-process)))
          (aset subscriber 5 (run-at-time 0.2 nil #'beads-monitor--deliver subscriber))
        (let ((event (aref subscriber 4)))
          (aset subscriber 3 nil)
          (condition-case err
              (with-current-buffer buffer (funcall (aref subscriber 2) event))
            (error (message "Beads monitor callback failed: %s"
                            (error-message-string err)))))))))

(defun beads-monitor--notify (state event)
  "Notify subscribers of STATE about EVENT, coalescing while they are busy."
  (dolist (subscriber (copy-sequence (beads-monitor--state-subscribers state)))
    (if (aref subscriber 3)
        ;; Several events while busy require a complete refresh.
        (aset subscriber 4 nil)
      (aset subscriber 3 t)
      (aset subscriber 4 event))
    (unless (timerp (aref subscriber 5))
      (aset subscriber 5 (run-at-time 0 nil #'beads-monitor--deliver subscriber)))))

(defun beads-monitor--filter (process chunk)
  "Consume event stream CHUNK from PROCESS."
  (when-let* ((state (process-get process 'beads-monitor-state)))
    (let ((pending (concat (or (beads-monitor--state-pending state) "") chunk))
          newline)
      (while (setq newline (string-match "\n" pending))
        (let ((line (substring pending 0 newline)))
          (setq pending (substring pending (1+ newline)))
          (unless (string-empty-p line)
            (condition-case nil
                (let* ((event (json-parse-string line :object-type 'alist :array-type 'list
                                                 :null-object nil :false-object :json-false))
                       (event (beads--normalize-json event))
                       (seq (beads-object-get event "seq")))
                  (if (and (integerp seq) (> seq (beads-monitor--state-seq state)))
                      (progn (setf (beads-monitor--state-seq state) seq)
                             (unless (beads-monitor--state-baseline state)
                               (beads-monitor--notify state event)))
                    (unless (integerp seq) (beads-monitor--notify state nil))))
              (error (beads-monitor--notify state nil))))))
      (setf (beads-monitor--state-pending state) pending))))

(defun beads-monitor--start (state)
  "Start the event process for STATE."
  (setf (beads-monitor--state-retry state) nil)
  (when (beads-monitor--state-subscribers state)
    (condition-case err
        (let* ((default-directory (beads-monitor--state-workspace state))
               (process
                (make-process
                 :name "beads-events"
                 :command (append (list (beads--resolve-executable
                                         (beads-monitor--state-executable state)))
                                  (beads-monitor--state-database state)
                                  (append (list "events" "tail" "--since"
                                                (number-to-string (beads-monitor--state-seq state)))
                                          (unless (beads-monitor--state-baseline state)
                                            (list "--follow"))))
                 :coding 'utf-8-unix :connection-type 'pipe :noquery t
                 :filter #'beads-monitor--filter :sentinel #'beads-monitor--sentinel)))
          (process-put process 'beads-monitor-state state)
          (setf (beads-monitor--state-process state) process
                (beads-monitor--state-pending state) ""))
      (error
       (message "Beads event stream failed: %s" (error-message-string err))
       (beads-monitor--notify state nil)
       (setf (beads-monitor--state-retry state)
             (run-at-time beads-monitor-retry-delay nil #'beads-monitor--start state))))))

(defun beads-monitor--sentinel (process _event)
  "Restart PROCESS after unexpected termination."
  (when (memq (process-status process) '(exit signal failed))
    (when-let* ((state (process-get process 'beads-monitor-state)))
      (when (eq process (beads-monitor--state-process state))
        (setf (beads-monitor--state-process state) nil
              (beads-monitor--state-pending state) "")
        (when (beads-monitor--state-subscribers state)
          (cond
           ((and (beads-monitor--state-baseline state)
                 (= (process-exit-status process) 0))
            ;; Start following from the captured head.  Re-read after the head
            ;; was captured so an update during the initial read is not lost.
            (setf (beads-monitor--state-baseline state) nil)
            (beads-monitor--notify state nil)
            (beads-monitor--start state))
           (t
            ;; Rebaseline after a disconnect or an invalid/pruned cursor.
            (setf (beads-monitor--state-seq state) 0
                  (beads-monitor--state-baseline state) t)
            (beads-monitor--notify state nil)
            (setf (beads-monitor--state-retry state)
                  (run-at-time beads-monitor-retry-delay nil #'beads-monitor--start state)))))))))

(defun beads-monitor--poll (state)
  "Check STATE's workspace snapshot without blocking Emacs."
  (setf (beads-monitor--state-snapshot-timer state) nil)
  (when (and (beads-monitor--state-subscribers state)
             (not (process-live-p (beads-monitor--state-snapshot-process state))))
    (beads-monitor--check-journal state)
    (let ((buffer (generate-new-buffer " *Beads snapshot*"))
          (errors (generate-new-buffer " *Beads snapshot errors*"))
          (default-directory (beads-monitor--state-workspace state)))
      (condition-case err
          (let ((process
                 (make-process
                  :name "beads-snapshot" :buffer buffer :stderr errors
                  :noquery t :connection-type 'pipe :coding 'utf-8-unix
                  :command (append (list (beads--resolve-executable
                                          (beads-monitor--state-executable state)))
                                   (beads-monitor--state-database state)
                                   (list "export" "--all"))
                  :sentinel
                  (lambda (proc _event)
                    (when (memq (process-status proc) '(exit signal failed))
                      (when (and (= (process-exit-status proc) 0)
                                 (buffer-live-p buffer)
                                 (beads-monitor--state-subscribers state))
                        (let ((snapshot (with-current-buffer buffer
                                          (secure-hash 'sha256 (current-buffer)))))
                          (unless (equal snapshot (beads-monitor--state-snapshot state))
                            (setf (beads-monitor--state-snapshot state) snapshot)
                            (beads-monitor--notify state nil))))
                      (when (buffer-live-p buffer) (kill-buffer buffer))
                      (when (buffer-live-p errors) (kill-buffer errors))
                      (setf (beads-monitor--state-snapshot-process state) nil)
                      (when (beads-monitor--state-subscribers state)
                        (setf (beads-monitor--state-snapshot-timer state)
                              (run-at-time beads-monitor-poll-interval nil
                                           #'beads-monitor--poll state))))))))
            (setf (beads-monitor--state-snapshot-process state) process))
        (error
         (kill-buffer buffer)
         (kill-buffer errors)
         (message "Beads snapshot failed: %s" (error-message-string err))
         (setf (beads-monitor--state-snapshot-timer state)
               (run-at-time beads-monitor-poll-interval nil #'beads-monitor--poll state)))))))

(defun beads-monitor-subscribe (workspace callback)
  "Subscribe CALLBACK to changes in WORKSPACE and return an unsubscribe function.
CALLBACK receives a string-keyed event alist, or nil when a full refresh is
needed.  Multiple subscriptions share one process."
  (let* ((workspace (let ((beads-workspace nil))
                      (beads-workspace-root workspace)))
         (database (beads--database-arguments workspace))
         (key (beads-monitor--key workspace database))
         (state (or (gethash key beads-monitor--states)
                    (let ((new (beads-monitor--make-state
                                :workspace workspace :database database
                                :executable beads-br-executable :seq 0 :baseline t)))
                      (puthash key new beads-monitor--states)
                      new)))
         (token (make-symbol "beads-monitor")))
    (let ((subscriber (vector token (current-buffer) callback nil nil nil)))
      (push subscriber (beads-monitor--state-subscribers state))
      (when (beads-monitor--state-journal-status state)
        (aset subscriber 3 t)
        (aset subscriber 5 (run-at-time 0 nil #'beads-monitor--deliver subscriber))))
    (unless (or (beads-monitor--state-process state)
                (beads-monitor--state-retry state))
      (beads-monitor--start state)
      (beads-monitor--poll state))
    (lambda ()
      (dolist (subscriber (beads-monitor--state-subscribers state))
        (when (eq (aref subscriber 0) token)
          (when (timerp (aref subscriber 5)) (cancel-timer (aref subscriber 5)))
          (aset subscriber 3 nil)))
      (setf (beads-monitor--state-subscribers state)
            (cl-remove-if (lambda (subscriber) (eq (aref subscriber 0) token))
                          (beads-monitor--state-subscribers state)))
      (unless (beads-monitor--state-subscribers state)
        (when (timerp (beads-monitor--state-retry state))
          (cancel-timer (beads-monitor--state-retry state)))
        (when (timerp (beads-monitor--state-snapshot-timer state))
          (cancel-timer (beads-monitor--state-snapshot-timer state)))
        (when (process-live-p (beads-monitor--state-snapshot-process state))
          (delete-process (beads-monitor--state-snapshot-process state)))
        (when (process-live-p (beads-monitor--state-journal-process state))
          (delete-process (beads-monitor--state-journal-process state)))
        (when (process-live-p (beads-monitor--state-process state))
          (delete-process (beads-monitor--state-process state)))
        (remhash key beads-monitor--states)))))

(provide 'beads-monitor)
;;; beads-monitor.el ends here
