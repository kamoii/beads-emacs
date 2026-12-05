;;; beads-bd-integration-test.el --- 実際のbdとの統合テスト -*- lexical-binding: t; -*-

(require 'ert)
(require 'beads-core)

(ert-deftest beads-bd-integration-create-update-list ()
  "独立したbdワークスペースで実際のコマンドを検証する。"
  (skip-unless (and (getenv "BEADS_BD_INTEGRATION") (executable-find "bd")))
  (let* ((root (make-temp-file "beads-bd-integration-" t))
         (default-directory root)
         (process-environment (copy-sequence process-environment))
         (beads-br-executable "bd")
         (beads-database-file nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "dolt-config" root))
          (setenv "DOLT_ROOT_PATH" (expand-file-name "dolt-config" root))
          (with-temp-buffer
            (should (zerop (process-file "bd" nil t nil "init" "--prefix" "test"
                                         "--non-interactive" "--skip-agents"
                                         "--skip-hooks"))))
          (let* ((created (beads-br-sync '("create" "integration" "--json")
                                         root))
                 (id (alist-get "id" created nil nil #'equal)))
            (should (stringp id))
            (beads-br-sync (list "update" id "--notes" "調査メモ" "--json") root)
            (beads-br-sync (list "comments" "add" id "コメント" "--json") root)
            (beads-br-sync (list "label" "add" id "sample" "--json") root)
            (let* ((result (beads-br-sync (list "show" id "--include-comments"
                                                 "--include-dependents" "--json") root))
                   (issue (car (beads-json-issues result))))
              (should (equal (alist-get "notes" issue nil nil #'equal) "調査メモ"))
              (should (member "sample" (alist-get "labels" issue nil nil #'equal)))
              (let* ((comments (alist-get "comments" issue nil nil #'equal))
                     (text (alist-get "text" (car comments) nil nil #'equal)))
                (should (equal text "コメント"))))
            (should (seq-some (lambda (issue)
                                (equal (alist-get "id" issue nil nil #'equal) id))
                              (beads-json-issues
                               (beads-br-sync '("list" "--all" "--json") root))))))
      (delete-directory root t))))

(provide 'beads-bd-integration-test)
;;; beads-bd-integration-test.el ends here
