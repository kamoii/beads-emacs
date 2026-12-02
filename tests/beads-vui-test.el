;;; beads-vui-test.el --- Tests for Beads Vui components -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'beads-vui)

(ert-deftest beads-vui-updated-age-boundaries ()
  (let ((now (encode-time 0 0 12 1 1 2026 t)))
    (dolist (case '((0 "0m" beads-vui-age-minute-face)
                    (3599 "59m" beads-vui-age-minute-face)
                    (3600 "1h" beads-vui-age-hour-face)
                    (86399 "23h" beads-vui-age-hour-face)
                    (86400 "1d" beads-vui-age-day-face)
                    (2591999 "29d" beads-vui-age-day-face)
                    (2592000 "1mo" beads-vui-age-month-face)
                    (31535999 "12mo" beads-vui-age-month-face)
                    (31536000 "1y" shadow)))
      (let ((timestamp (format-time-string
                        "%Y-%m-%dT%H:%M:%SZ"
                        (time-subtract now (seconds-to-time (car case))) t)))
        (should (equal (beads-vui--updated-age timestamp now)
                       (cons (cadr case) (caddr case))))))
    (should (equal (beads-vui--updated-age nil now) '("?" . shadow)))
    (should (equal (beads-vui--updated-age "invalid" now) '("?" . shadow)))
    (should (equal (beads-vui--updated-age "2026-01-02T00:00:00Z" now)
                   '("0m" . beads-vui-age-minute-face)))))

(ert-deftest beads-vui-updated-age-is-on-right-edge ()
  (let ((name " *beads-vui-age-test*"))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (split-window-right 60)
          (switch-to-buffer (get-buffer-create name))
          (let ((width (window-body-width)))
            (vui-mount (vui-component 'beads-issue-list-table
                                      :issues '((("id" . "foo-1") ("title" . "Example")
                                                 ("status" . "open") ("priority" . 1)))
                                      :on-open #'ignore) name t)
            (with-current-buffer name
              (goto-char (point-min))
              (forward-line 1)
              (end-of-line)
              (should (= (current-column) width))
              (should (eq (char-before) ??)))))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest beads-vui-echoes-truncated-id-at-point ()
  (let ((name " *beads-vui-echo-test*") messages)
    (unwind-protect
        (with-current-buffer (get-buffer-create name)
          (beads-vui-list-mode)
          (vui-mount (vui-component 'beads-issue-list-table
                                    :issues '((("id" . "very-long-issue-id")
                                               ("priority" . 1)))
                                    :on-open #'ignore) name t)
          (goto-char (point-min))
          (search-forward "...")
          (backward-char 2)
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest args)
                       (push (apply #'format format-string args) messages))))
            (beads-vui--echo-truncated-id)
            (should (equal messages '("very-long-issue-id")))
            (beads-vui--echo-truncated-id)
            (should (= (length messages) 1))
            (goto-char (point-min))
            (beads-vui--echo-truncated-id)
            (should (= (length messages) 1))))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest beads-issue-list-table-uses-compact-columns-and-priority-faces ()
  (let ((issues (cl-loop for priority from 0 to 4
                         collect `(("id" . ,(format "long-issue-identifier-%s" priority))
                                   ("title" . "Example") ("status" . "open")
                                   ("priority" . ,priority))))
        opened)
    (unwind-protect
        (progn
          (vui-mount (vui-component 'beads-issue-list-table :issues issues
                                    :on-open (lambda (id) (setq opened id)))
                     " *beads-vui-priority-test*" t)
          (with-current-buffer " *beads-vui-priority-test*"
            (goto-char (point-min))
            (should (looking-at "P  Status"))
            (dolist (pair '(("P0" . beads-priority-0-face)
                            ("P1" . beads-priority-1-face)
                            ("P2" . beads-priority-2-face)
                            ("P3" . beads-priority-low-face)
                            ("P4" . beads-priority-low-face)))
              (goto-char (point-min))
              (search-forward (car pair))
              (should (eq (get-text-property (1- (point)) 'face) (cdr pair))))
            (goto-char (point-min))
            (search-forward "long-")
            (let ((button (button-at (1- (point)))))
              (should button)
              (should (= (- (button-end button) (button-start button)) 12))
              (button-activate button)
              (should (equal opened "long-issue-identifier-0")))
            (goto-char (point-min))
            (forward-line 1)
            (search-forward "open")
            (should (= (- (current-column) 4) 3))))
      (when-let* ((buffer (get-buffer " *beads-vui-priority-test*")))
        (kill-buffer buffer)))))

(ert-deftest beads-vui-updated-age-rendering-has-age-face ()
  (let ((name " *beads-vui-age-face-test*"))
    (unwind-protect
        (progn
          (vui-mount
           (vui-component 'beads-issue-list-table
                          :issues `((("id" . "foo-1")
                                     ("title" . "Example")
                                     ("updated_at" . ,(format-time-string
                                                        "%Y-%m-%dT%H:%M:%SZ"
                                                        (current-time) t))))
                          :on-open #'ignore) name t)
          (with-current-buffer name
            (goto-char (point-min))
            (search-forward "0m")
            (should (eq (get-text-property (1- (point)) 'face)
                        'beads-vui-age-minute-face))))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest beads-vui-list-provides-menu-and-selected-issue ()
  (let ((name " *beads-vui-menu-test*"))
    (unwind-protect
        (with-current-buffer (get-buffer-create name)
          (beads-vui-list-mode)
          (should (eq (key-binding (kbd "?")) #'beads-vui-list-menu))
          (vui-mount (vui-component 'beads-issue-list-table
                                    :issues '((("id" . "foo-1")
                                               ("title" . "Example")))
                                    :on-open #'ignore) name t)
          (goto-char (point-min))
          (search-forward "foo-1")
          (backward-char)
          (should (eq (key-binding (kbd "?")) #'beads-vui-list-menu))
          (should (equal (beads-edit-current-id) "foo-1")))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest beads-vui-list-direct-keys-match-list-mode ()
  (let ((name " *beads-vui-keys-test*") created)
    (unwind-protect
        (with-current-buffer (get-buffer-create name)
          (beads-vui-list-mode)
          (vui-mount (vui-component 'beads-issue-list-table
                                    :issues '((("id" . "foo-1")
                                               ("title" . "Example")))
                                    :on-open #'ignore) name t)
          (goto-char (point-min))
          (search-forward "foo-1")
          (backward-char)
          (dolist (key '("a" "o" "O" "X" "i" "p" "r" "b" "l" "/"
                         "c" "C" "e" "x" "R"))
            (should (eq (key-binding (kbd key))
                        (lookup-key beads-list-mode-map (kbd key)))))
          (cl-letf (((symbol-function 'beads-create)
                     (lambda () (interactive) (setq created t))))
            (call-interactively (key-binding (kbd "c")))
            (should created)))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest beads-issue-list-table-displays-and-opens-an-issue ()
  (let (opened)
    (unwind-protect
        (progn
          (vui-mount
           (vui-component 'beads-issue-list-table
                          :issues '((("id" . "foo-1") ("title" . "Example")
                                     ("status" . "open") ("priority" . 1)))
                          :on-open (lambda (id) (setq opened id)))
           " *beads-vui-test*")
          (with-current-buffer " *beads-vui-test*"
            (goto-char (point-min))
            (search-forward "Example")
            (goto-char (point-min))
            (search-forward "foo-1")
            (button-activate (button-at (1- (point))))
            (should (equal opened "foo-1"))))
      (when-let* ((buffer (get-buffer " *beads-vui-test*")))
        (kill-buffer buffer)))))

(ert-deftest beads-vui-ret-opens-the-issue-from-each-column ()
  (let ((name " *beads-vui-row-test*") opened)
    (unwind-protect
        (with-current-buffer (get-buffer-create name)
          (beads-vui-list-mode)
          (vui-mount
           (vui-component 'beads-issue-list-table
                          :issues '((("id" . "foo-1") ("title" . "Example")
                                     ("status" . "open") ("priority" . 1))
                                    (("id" . "foo-2") ("title" . "Other")
                                     ("status" . "closed") ("priority" . 2)))
                          :on-open (lambda (id) (setq opened id))) name t)
          (should-not (string-match-p "\\[foo-" (buffer-string)))
          (dolist (text '("P1" "open" "foo-1" "Example"))
            (goto-char (point-min))
            (search-forward text)
            (backward-char)
            (setq opened nil)
            (call-interactively (key-binding (kbd "RET")))
            (should (equal opened "foo-1")))
          (goto-char (point-min))
          (search-forward "Other")
          (backward-char)
          (call-interactively (key-binding (kbd "RET")))
          (should (equal opened "foo-2"))
          (end-of-line)
          (setq opened nil)
          (call-interactively (key-binding (kbd "RET")))
          (should (equal opened "foo-2")))
      (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))

(ert-deftest beads-vui-browser-loads-and-retries-after-error ()
  (let (success failure calls)
    (unwind-protect
        (cl-letf (((symbol-function 'beads-br-async)
                   (lambda (args ok err workspace &optional _buffer)
                     (push (list args workspace) calls)
                     (setq success ok failure err))))
          (vui-mount (vui-component 'beads-issue-list
                                    :workspace "/tmp/work/")
                     " *beads-vui-browser-test*" t)
          (should (equal (car calls) '(("list" "--all" "--json") "/tmp/work/")))
          (funcall failure '(:stderr "Network failure"))
          (sleep-for 0.05)
          (with-current-buffer " *beads-vui-browser-test*"
            (should (string-match-p "Network failure" (buffer-string)))
            (goto-char (point-min))
            (search-forward "Refresh")
            (button-activate (button-at (1- (point)))))
          (should (= (length calls) 2))
          (funcall success '(("issues" . ((("id" . "demo-1")
                                            ("title" . "Example"))))))
          (sleep-for 0.05)
          (with-current-buffer " *beads-vui-browser-test*"
            (should (string-match-p "Example" (buffer-string)))))
      (when-let* ((buffer (get-buffer " *beads-vui-browser-test*")))
        (kill-buffer buffer)))))

(ert-deftest beads-vui-refresh-keeps-list-and-selected-window ()
  (let (success)
    (unwind-protect
        (cl-letf (((symbol-function 'beads-br-async)
                   (lambda (_args ok _err _workspace &optional _buffer)
                     (setq success ok) nil)))
          (with-current-buffer (get-buffer-create " *beads-vui-refresh-test*")
            (beads-vui-list-mode)
            (setq-local beads-workspace "/tmp/work/")
            (vui-mount (vui-component 'beads-issue-list
                                      :workspace beads-workspace)
                       (buffer-name) t))
          (funcall success '(("issues" . ((("id" . "demo-1")
                                            ("title" . "Example"))))))
          (sleep-for 0.05)
          (let ((selected (selected-window)))
            (with-current-buffer " *beads-vui-refresh-test*"
              (beads-vui-list-refresh)
              (sleep-for 0.05)
              (should (string-match-p "Example" (buffer-string))))
            (should (eq selected (selected-window)))))
      (when-let* ((buffer (get-buffer " *beads-vui-refresh-test*")))
        (kill-buffer buffer)))))

(ert-deftest beads-vui-refresh-keeps-empty-list-visible ()
  (let (success)
    (unwind-protect
        (cl-letf (((symbol-function 'beads-br-async)
                   (lambda (_args ok _err _workspace &optional _buffer)
                     (setq success ok) nil)))
          (with-current-buffer (get-buffer-create " *beads-vui-empty-test*")
            (beads-vui-list-mode)
            (setq-local beads-workspace "/tmp/work/")
            (vui-mount (vui-component 'beads-issue-list :workspace beads-workspace)
                       (buffer-name) t))
          (funcall success '(("issues" . nil)))
          (sleep-for 0.05)
          (with-current-buffer " *beads-vui-empty-test*"
            (should (string-match-p "No issues" (buffer-string)))
            (beads-vui-list-refresh)
            (sleep-for 0.05)
            (should (string-match-p "No issues" (buffer-string)))))
      (when-let* ((buffer (get-buffer " *beads-vui-empty-test*")))
        (kill-buffer buffer)))))

(provide 'beads-vui-test)
;;; beads-vui-test.el ends here
