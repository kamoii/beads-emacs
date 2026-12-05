;;; beads-edit-test.el --- Tests for beads-edit  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dave Beckett
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'test-helper)
(require 'beads-edit)

(ert-deftest beads-edit-notes-save-preserves-text-and-concurrency-guard ()
  (with-temp-buffer
    (org-mode)
    (setq-local beads-notes--id "x-1" beads-notes--workspace "/tmp/"
                beads-notes--updated-at "2026-01-01T00:00:00Z"
                beads-notes--original "最初の調査\n")
    (insert "最初の調査\n* 続き\n")
    (let (args closed refreshed)
      (cl-letf (((symbol-function 'beads-edit--read-issue)
                 (lambda (&rest _) '((updated_at . "2026-01-01T00:00:00Z"))))
                ((symbol-function 'beads-br-sync)
                 (lambda (arguments _workspace) (setq args arguments)))
                ((symbol-function 'quit-window) (lambda (&rest _) (setq closed t)))
                ((symbol-function 'beads-edit--refresh-workspace)
                 (lambda (_) (setq refreshed t))))
        (beads-notes-save)
        (should (equal args '("update" "x-1" "--notes" "最初の調査\n* 続き\n" "--json")))
        (should closed)
        (should refreshed)))))

(ert-deftest beads-edit-notes-failed-save-keeps-buffer-and-text ()
  (with-temp-buffer
    (org-mode)
    (setq-local beads-notes--id "x-1" beads-notes--workspace "/tmp/"
                beads-notes--updated-at "2026-01-01T00:00:00Z"
                beads-notes--original "before")
    (insert "before\nafter")
    (let (closed)
      (cl-letf (((symbol-function 'beads-br-sync)
                 (lambda (&rest _) (error "Issue changed")))
                ((symbol-function 'quit-window) (lambda (&rest _) (setq closed t))))
        (should-error (beads-notes-save))
        (should-not closed)
        (should (equal (buffer-string) "before\nafter"))
        (should (buffer-modified-p))))))

(ert-deftest beads-edit-notes-shortening-requires-confirmation ()
  (with-temp-buffer
    (org-mode)
    (setq-local beads-notes--id "x-1" beads-notes--workspace "/tmp/"
                beads-notes--updated-at "2026-01-01T00:00:00Z"
                beads-notes--original "あいうえおabc")
    (insert "あい")
    (let (args)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'beads-edit--read-issue)
                 (lambda (&rest _) '((updated_at . "2026-01-01T00:00:00Z"))))
                ((symbol-function 'beads-br-sync)
                 (lambda (arguments _workspace) (setq args arguments)))
                ((symbol-function 'quit-window) #'ignore)
                ((symbol-function 'beads-edit--refresh-workspace) #'ignore))
        (beads-notes-save)
        (should (equal args '("update" "x-1" "--notes" "あい" "--json")))))))

(ert-deftest beads-edit-notes-conflict-keeps-editor-open ()
  (with-temp-buffer
    (org-mode)
    (setq-local beads-notes--id "x-1" beads-notes--workspace "/tmp/"
                beads-notes--updated-at "old" beads-notes--original "before")
    (insert "after")
    (let (updated closed)
      (cl-letf (((symbol-function 'beads-edit--read-issue)
                 (lambda (&rest _) '((updated_at . "new"))))
                ((symbol-function 'beads-br-sync) (lambda (&rest _) (setq updated t)))
                ((symbol-function 'quit-window) (lambda (&rest _) (setq closed t))))
        (should-error (beads-notes-save) :type 'user-error)
        (should-not updated)
        (should-not closed)
        (should (buffer-modified-p))))))

(defmacro beads-edit-test--capture-mutation (binding &rest body)
  "Run BODY and bind BINDING to arguments passed to the mutation boundary."
  (declare (indent 1) (debug (symbolp body)))
  `(let (,binding)
     (cl-letf (((symbol-function 'beads-edit--mutate)
                (lambda (arguments workspace action &optional callback)
                  (setq ,binding (list arguments workspace action callback)))))
       ,@body)
     ,binding))

(ert-deftest beads-edit-known-issues-uses-list-all-object-envelope ()
  (let (captured)
    (cl-letf (((symbol-function 'beads-br-sync)
               (lambda (arguments workspace)
                 (setq captured (list arguments workspace))
                 (beads-test-json
                  "{\"issues\":[{\"id\":\"bve-1\",\"title\":\"One\"}]}"))))
      (let ((issues (beads-edit--known-issues "/tmp/work/")))
        (should (equal captured
                       '(("list" "--all" "--json") "/tmp/work/")))
        (should (equal (beads-object-get (car issues) 'id) "bve-1"))))))

(ert-deftest beads-edit-create-builds-exact-command ()
  (beads-test-with-workspace
   (let ((answers '("New issue" "Description")))
     (let ((call
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _arguments) (pop answers)))
                      ((symbol-function 'beads-edit--read-choice)
                       (lambda (prompt _choices &optional _default)
                         (if (string-prefix-p "Type" prompt) "feature" "1")))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
              (beads-edit-test--capture-mutation captured
                                                 (beads-create root)))))
       (should (equal (car call)
                      '("create" "New issue" "--type" "feature"
                        "--priority" "1" "--description" "Description"
                        "--json")))
       (should (string= (cadr call)
                        (file-name-as-directory (file-truename root))))
       (should (equal (caddr call) "Created issue")))))
  (beads-test-with-workspace
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _args) "  "))
             ((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
             ((symbol-function 'beads-edit--read-choice)
              (lambda (&rest _args) "task")))
     (should-error (beads-create root) :type 'user-error))))

(ert-deftest beads-edit-update-builds-field-specific-command ()
  (beads-test-with-workspace
   (let ((call
          (cl-letf (((symbol-function 'beads-edit--read-issue)
                     (lambda (_id _workspace)
                       '(("id" . "bve-2") ("priority" . 2))))
                    ((symbol-function 'beads-edit--read-choice)
                     (lambda (prompt _choices &optional _default)
                       (if (string-prefix-p "Field" prompt)
                           "priority"
                         "0"))))
            (beads-edit-test--capture-mutation captured
                                               (beads-update "bve-2" root)))))
     (should (equal (car call)
                    '("update" "bve-2" "--priority" "0" "--json")))
     (should (equal (caddr call) "Updated bve-2")))))

(ert-deftest beads-edit-create-child-uses-selected-parent ()
  (beads-test-with-workspace
   (let ((answers '("Child task" "")) title-prompt)
     (cl-letf (((symbol-function 'beads-edit-current-id)
                (lambda (_prompt _workspace) "bve-parent"))
               ((symbol-function 'beads-edit--read-issue)
                (lambda (_id _workspace) '(("title" . "Parent task"))))
               ((symbol-function 'read-string)
                (lambda (prompt &rest _)
                  (unless title-prompt (setq title-prompt prompt))
                  (pop answers)))
               ((symbol-function 'beads-edit--read-choice)
                (lambda (prompt &rest _)
                  (if (string-prefix-p "Type" prompt) "task" "2")))
               ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
       (let ((call (beads-edit-test--capture-mutation captured
                     (beads-create-child nil root))))
         (should (string-match-p "bve-parent Parent task" title-prompt))
         (should (equal (car call) '("create" "Child task" "--type" "task"
                                     "--priority" "2" "--parent" "bve-parent" "--json")))
         (should (equal (cadr call) (file-name-as-directory (file-truename root)))))))))

(ert-deftest beads-edit-due-input-defaults-and-explicit-values ()
  (beads-test-with-workspace
   (let ((beads-edit-default-due-time "17:00"))
     (dolist (case '(("2026-10-03" . "2026-10-03T17:00:00")
                     ("2026-10-03 18:30" . "2026-10-03T18:30:00")))
       (let ((call (cl-letf (((symbol-function 'beads-edit--read-issue)
                              (lambda (&rest _) nil))
                             ((symbol-function 'beads-edit--read-choice)
                              (lambda (&rest _) "due"))
                             ((symbol-function 'org-read-date)
                              (lambda (&rest _) (car case))))
                     (beads-edit-test--capture-mutation captured
                       (beads-update "bve-2" root)))))
         (should (string-prefix-p (cdr case) (nth 3 (car call))))))
     (let ((beads-edit-default-due-time "08:30"))
       (should (string-prefix-p "2026-10-03T08:30:00"
                                (beads-edit--due-value "2026-10-03"))))
     (should-error (beads-edit--due-value "2026-02-30") :type 'user-error))
   (let ((answers '("New issue" "")))
     (let ((call (cl-letf (((symbol-function 'read-string)
                            (lambda (&rest _) (pop answers)))
                           ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                           ((symbol-function 'org-read-date) (lambda (&rest _) "2026-10-03"))
                           ((symbol-function 'beads-edit--read-choice)
                            (lambda (prompt &rest _)
                              (if (string-prefix-p "Type" prompt) "task" "2"))))
                   (beads-edit-test--capture-mutation captured (beads-create root)))))
       (should (string-prefix-p "2026-10-03T17:00:00"
                                (cadr (member "--due" (car call)))))))))

(ert-deftest beads-edit-org-date-input-and-clear ()
  (let ((org-read-date-popup-calendar nil))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "2026-10-03")))
      (should (string-prefix-p "2026-10-03T17:00:00" (beads-edit--read-due))))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "2026-10-03 18:30")))
      (should (string-prefix-p "2026-10-03T18:30:00" (beads-edit--read-due))))
    (cl-letf (((symbol-function 'read-string) (lambda (_prompt input &rest _)
                                                (should-not input) "")))
      (should (equal (beads-edit--read-due "2026-10-03T08:00:37Z")
                     "2026-10-03T08:00:37Z")))
    (dolist (case '(("2026-10-04" . "2026-10-04T17:00:00")
                    ("2026-10-04 18:30" . "2026-10-04T18:30:00")))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (car case))))
        (should (string-prefix-p (cdr case)
                                 (beads-edit--read-due "2026-10-03T08:00:37Z"))))))
  (beads-test-with-workspace
   (let ((called nil))
     (cl-letf (((symbol-function 'beads-edit--read-issue)
                (lambda (&rest _) '(("due_at" . "2026-10-03T08:00:00Z"))))
               ((symbol-function 'beads-edit--read-choice) (lambda (&rest _) "clear due"))
               ((symbol-function 'org-read-date) (lambda (&rest _) (setq called t))))
       (let ((call (beads-edit-test--capture-mutation captured
                     (beads-update "bve-2" root))))
         (should (equal (car call) '("update" "bve-2" "--due" "" "--json")))
         (should-not called))))))

(ert-deftest beads-edit-due-opens-calendar-on-current-date ()
  (beads-test-with-workspace
   (let ((org-read-date-popup-calendar t)
         (original "2030-10-03T08:00:37Z") selected)
     (cl-letf (((symbol-function 'beads-edit--read-issue)
                (lambda (&rest _) `(("due_at" . ,original))))
               ((symbol-function 'beads-edit--read-choice) (lambda (&rest _) "due"))
               ((symbol-function 'read-string)
                (lambda (_prompt input &rest _)
                  (should-not input)
                  (setq selected (with-current-buffer calendar-buffer
                                   (calendar-cursor-to-date t)))
                  "")))
       (let ((call (beads-edit-test--capture-mutation captured
                     (beads-update "bve-2" root))))
         (should (equal selected '(10 3 2030)))
         (should (equal (nth 3 (car call)) original)))))))

(ert-deftest beads-edit-due-displays-calendar-at-bottom ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((org-read-date-popup-calendar t)
           (original-window (selected-window))
           (original-buffer (window-buffer original-window))
           (other-window (split-window-right))
           (other-buffer (get-buffer-create " *beads-calendar-other*"))
           (display-buffer-alist '((".*Calendar.*" display-buffer-same-window)))
           calendar-window)
      (unwind-protect
          (progn
            (set-window-buffer other-window other-buffer)
            (cl-letf (((symbol-function 'read-string)
                       (lambda (_prompt input &rest _)
                         (setq calendar-window (get-buffer-window calendar-buffer))
                         (should (eq (window-parameter calendar-window 'window-side) 'bottom))
                         (should (eq (window-buffer other-window) other-buffer))
                         (should (eq (window-buffer original-window) original-buffer))
                         (or input ""))))
              (beads-edit--read-due "2030-10-03T08:00:37Z"))
            (should (window-live-p original-window)))
        (kill-buffer other-buffer)))))

(ert-deftest beads-edit-claim-reopen-and-undefer-build-exact-commands ()
  (beads-test-with-workspace
   (let ((claim (beads-edit-test--capture-mutation captured
                                                   (beads-claim "bve-3" root))))
     (should (equal (car claim)
                    '("update" "bve-3" "--claim" "--json"))))
   (let ((reopen
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _args) "Needed again")))
            (beads-edit-test--capture-mutation captured
                                               (beads-reopen "bve-3" root)))))
     (should (equal (car reopen)
                    '("reopen" "bve-3" "--reason" "Needed again"
                      "--json"))))
   (let ((undefer (beads-edit-test--capture-mutation captured
                                                     (beads-undefer "bve-3" root))))
     (should (equal (car undefer)
                    '("undefer" "bve-3" "--json"))))))

(ert-deftest beads-edit-close-requires-confirmation-and-passes-reason ()
  (beads-test-with-workspace
   (let ((call
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _args) "Completed after review"))
                    ((symbol-function 'y-or-n-p)
                     (lambda (prompt)
                       (should (equal prompt "Close bve-4? "))
                       t)))
            (beads-edit-test--capture-mutation captured
                                               (beads-close "bve-4" root)))))
     (should (equal (car call)
                    '("close" "bve-4" "--reason"
                      "Completed after review" "--json"))))
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _args) ""))
             ((symbol-function 'y-or-n-p) (lambda (&rest _args) nil)))
     (should-error (beads-close "bve-4" root) :type 'user-error))))

(ert-deftest beads-edit-defer-and-comment-reject-empty-values ()
  (beads-test-with-workspace
   (cl-letf (((symbol-function 'read-string) (lambda (&rest _args) "  ")))
     (should-error (beads-defer "bve-5" root) :type 'user-error)
     (should-error (beads-add-comment "bve-5" root) :type 'user-error))
   (let ((defer
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _args) "+1w")))
            (beads-edit-test--capture-mutation captured
                                               (beads-defer "bve-5" root)))))
     (should (equal (car defer)
                    '("defer" "bve-5" "--until" "+1w" "--json"))))
   (let ((comment
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _args) "A useful comment")))
            (beads-edit-test--capture-mutation captured
                                               (beads-add-comment "bve-5" root)))))
     (should (equal (car comment)
                    '("comments" "add" "bve-5"
                      "A useful comment" "--json"))))))

(ert-deftest beads-edit-label-commands-use-installed-envelopes ()
  (beads-test-with-workspace
   (cl-letf (((symbol-function 'beads-br-sync)
              (lambda (_arguments _workspace)
                (beads-test-json
                 "{\"labels\":[{\"name\":\"emacs\"},{\"label\":\"ui\"},\"docs\"]}"))))
     (should (equal (beads-edit--labels root) '("emacs" "ui" "docs"))))
   (let ((add
          (cl-letf (((symbol-function 'beads-edit--labels)
                     (lambda (_workspace) '("emacs" "ui")))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _args) "ui")))
            (beads-edit-test--capture-mutation captured
                                               (beads-add-label "bve-6" root)))))
     (should (equal (car add)
                    '("label" "add" "bve-6" "ui" "--json"))))
   (let ((remove
          (cl-letf (((symbol-function 'beads-edit--read-issue)
                     (lambda (_id _workspace)
                       '(("labels" . ("emacs" "ui")))))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _args) "emacs")))
            (beads-edit-test--capture-mutation captured
                                               (beads-remove-label "bve-6" root)))))
     (should (equal (car remove)
                    '("label" "remove" "bve-6" "emacs"
                      "--json"))))))

(ert-deftest beads-edit-dependency-add-and-confirmed-remove-command-lines ()
  (beads-test-with-workspace
   (let ((add
          (cl-letf (((symbol-function 'beads-edit--read-id)
                     (lambda (&rest _args) "bve-target"))
                    ((symbol-function 'beads-edit--read-choice)
                     (lambda (&rest _args) "waits-for")))
            (beads-edit-test--capture-mutation captured
                                               (beads-add-dependency "bve-source" root)))))
     (should (equal (car add)
                    '("dep" "add" "bve-source" "bve-target" "--type"
                      "waits-for" "--json"))))
   (let ((remove
          (cl-letf (((symbol-function 'beads-edit--read-issue)
                     (lambda (_id _workspace)
                       '(("dependencies" .
                          ((("id" . "bve-target")
                            ("title" . "Target")))))))
                    ((symbol-function 'completing-read)
                     (lambda (&rest _args) "bve-target  Target"))
                    ((symbol-function 'y-or-n-p)
                     (lambda (prompt)
                       (should (equal prompt
                                      "Remove dependency bve-source -> bve-target? "))
                       t)))
            (beads-edit-test--capture-mutation captured
                                               (beads-remove-dependency "bve-source" root)))))
     (should (equal (car remove)
                    '("dep" "remove" "bve-source" "bve-target" "--json"))))))

(ert-deftest beads-edit-remove-dependency-does-not-mutate-when-declined ()
  (beads-test-with-workspace
   (let ((mutated nil))
     (cl-letf (((symbol-function 'beads-edit--read-issue)
                (lambda (_id _workspace)
                  '(("dependencies" .
                     ((("id" . "bve-target") ("title" . "Target")))))))
               ((symbol-function 'completing-read)
                (lambda (&rest _args) "bve-target  Target"))
               ((symbol-function 'y-or-n-p) (lambda (&rest _args) nil))
               ((symbol-function 'beads-edit--mutate)
                (lambda (&rest _args) (setq mutated t))))
       (beads-remove-dependency "bve-source" root))
     (should-not mutated))))

(ert-deftest beads-edit-mutate-reports-success-calls-back-and-refreshes ()
  (with-temp-buffer
    (let (async-arguments callback-value refreshed messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (push (apply #'format format-string arguments) messages)))
                ((symbol-function 'beads-br-async)
                 (lambda (arguments callback _error workspace buffer)
                   (setq async-arguments (list arguments workspace buffer))
                   (funcall callback '(("id" . "bve-new")))))
                ((symbol-function 'beads-edit--refresh-workspace)
                 (lambda (workspace) (setq refreshed workspace))))
        (beads-edit--mutate
         '("update" "bve-7" "--claim" "--json") "/tmp/work/"
         "Claimed bve-7"
         (lambda (json) (setq callback-value json))))
      (should (equal async-arguments
                     (list '("update" "bve-7" "--claim" "--json")
                           "/tmp/work/" (current-buffer))))
      (should (equal callback-value '(("id" . "bve-new"))))
      (should (equal refreshed "/tmp/work/"))
      (should (member "Claimed bve-7..." messages))
      (should (member "Claimed bve-7" messages)))))

(ert-deftest beads-edit-mutate-reports-concise-command-error ()
  (with-temp-buffer
    (let (reported)
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest arguments)
                   (setq reported (apply #'format format-string arguments))))
                ((symbol-function 'beads-br-async)
                 (lambda (_arguments _callback error-callback
                                     _workspace _buffer)
                   (funcall error-callback '(:stderr " bad command \n")))))
        (beads-edit--mutate '("bad") "/tmp/work/" "Changed issue"))
      (should (equal reported "Changed issue failed: bad command")))))

(provide 'beads-edit-test)

;;; beads-edit-test.el ends here
