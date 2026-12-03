;;; beads-org-test.el --- Tests for Org links to Beads issues  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dave Beckett
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'test-helper)
(require 'org)
(require 'beads-org)

(ert-deftest beads-org-link-stores-and-opens-issue ()
  (let ((workspace "/tmp/試験 project:一/")
        (id "issue-a:一")
        stored opened)
    (with-temp-buffer
      (beads-show-mode)
      (setq-local beads-workspace workspace
                  beads-show-id id
                  beads-show-issue '(("title" . "Issue title")))
      (setq stored (org-store-link nil))
      (should (string-match-p (regexp-quote "[issue-a:一 Issue title]") stored)))
    (with-temp-buffer
      (org-mode)
      (insert stored)
      (goto-char (point-min))
      (cl-letf (((symbol-function 'beads-display-issue)
                 (lambda (issue root) (setq opened (list issue root)))))
        (org-open-at-point)))
    (should (equal opened (list id workspace)))))

(ert-deftest beads-org-link-uses-id-when-title-is-unavailable ()
  (with-temp-buffer
    (beads-show-mode)
    (setq-local beads-workspace "/tmp/work/"
                beads-show-id "foo-abc"
                beads-show-issue nil)
    (should (string-match-p (regexp-quote "[foo-abc]") (org-store-link nil)))))

(ert-deftest beads-org-store-link-only-accepts-issue-details ()
  (with-temp-buffer
    (should-not (beads-org-store-link))))

(ert-deftest beads-org-follow-link-rejects-invalid-paths ()
  (should-error (beads-org-follow-link "missing-separator" nil)
                :type 'user-error)
  (should-error (beads-org-follow-link "relative::id" nil)
                :type 'user-error))

(provide 'beads-org-test)
;;; beads-org-test.el ends here
