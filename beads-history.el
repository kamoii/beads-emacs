;;; beads-history.el --- Dolt commit history components -*- lexical-binding: t; -*-

;;; Commentary:
;; Display database or issue commit history using independent bd requests.

;;; Code:

(require 'cl-lib)
(require 'vui)
(require 'beads-core)
(require 'beads-monitor)
(require 'time-date)

(defvar-local beads-history--cache nil
  "このバッファで表示したコミット履歴。")

(defun beads-history--cached (workspace issue-id)
  "WORKSPACEとISSUE-IDの表示済み履歴を返す。"
  (when beads-history--cache
    (gethash (list workspace issue-id beads-br-executable beads-database-file)
             beads-history--cache)))

(defun beads-history--remember (workspace issue-id entries)
  "WORKSPACEとISSUE-IDのENTRIESを現在のバッファに保持する。"
  (unless beads-history--cache
    (setq-local beads-history--cache (make-hash-table :test #'equal)))
  (puthash (list workspace issue-id beads-br-executable beads-database-file)
           (cons t entries) beads-history--cache))

(defun beads-history--date (date)
  "Format DATE in the local time zone."
  (if (not (stringp date)) ""
    (condition-case nil
        (let ((time (date-to-time date)))
          (format "%s(%s) %s" (format-time-string "%Y/%m/%d" time)
                  (aref ["日" "月" "火" "水" "木" "金" "土"] (nth 6 (decode-time time)))
                  (format-time-string "%H:%M:%S" time)))
      (error date))))

(defun beads-history--row (entry issue-id)
  "Render history ENTRY for ISSUE-ID, or for the full database if nil."
  (let* ((hash (beads-object-get entry (if issue-id 'CommitHash 'commit_hash)))
         (time (beads-object-get entry (if issue-id 'CommitDate 'date)))
         (author (beads-object-get entry (if issue-id 'Committer 'committer)))
         (issue (beads-object-get entry 'Issue))
         (summary (if issue-id (beads-object-get issue 'title)
                    (beads-object-get entry 'message))))
    (vui-text (format "%s  %s  %s%s"
                      (if (stringp hash) (substring hash 0 (min 8 (length hash))) "?")
                      (beads-history--date time) (or author "")
                      (if (and (stringp summary) (not (string-empty-p summary)))
                          (concat "  " (car (split-string summary "\n"))) ""))
              :help-echo (and (stringp hash) hash))))

(defun beads-history--arguments (issue-id)
  "Return bd history arguments for ISSUE-ID or the full database."
  (if issue-id
      (list "history" issue-id "--json")
    (list "sql" "SELECT * FROM dolt_log" "--json")))

(defun beads-history--request (arguments callback error-callback workspace buffer)
  "Request ARGUMENTS in WORKSPACE using BUFFER and invoke callbacks."
  (beads-command-async beads-br-executable arguments callback error-callback workspace buffer))

(vui-defcomponent beads-history (workspace &optional issue-id refresh-token)
  :state ((entries (cdr (beads-history--cached workspace issue-id)))
          (loaded (and (beads-history--cached workspace issue-id) t))
          (error-message nil))
  :render
  (let ((ok (vui-async-callback (json)
              (beads-history--remember workspace issue-id json)
              (vui-batch (vui-set-state :entries json)
                         (vui-set-state :loaded t)
                         (vui-set-state :error-message nil))))
        (fail (vui-async-callback (data)
                (let ((stderr (or (plist-get data :stderr) "")))
                  (vui-batch
                   (vui-set-state :loaded t)
                   (vui-set-state :error-message
                                  (if (and (not issue-id)
                                           (string-match-p "not yet supported in embedded mode" stderr))
                                      "全体のコミット履歴はserverモードで利用できます。"
                                    (if (string-empty-p (string-trim stderr))
                                        "コミット履歴を取得できませんでした。"
                                      (string-trim stderr)))))))))
    (vui-use-effect (workspace issue-id refresh-token)
      (let* ((active t)
             (owner (generate-new-buffer " *Beads history request*"))
             (fetch (lambda ()
                      (when (buffer-live-p owner)
                        (condition-case err
                            (beads-history--request (beads-history--arguments issue-id)
                                                    (lambda (json) (when active (funcall ok json)))
                                                    (lambda (data) (when active (funcall fail data)))
                                                    workspace owner)
                          (error (when active
                                   (funcall fail (list :stderr (error-message-string err)))))))))
             (notify (vui-async-callback (event)
                       (when (or (null issue-id) (null event)
                                 (equal issue-id (beads-object-get event 'issue_id))
                                 (equal issue-id (beads-object-get (beads-object-get event 'dep) 'target)))
                         (funcall fetch))))
             (unsubscribe (when beads-auto-refresh-on-change
                            (condition-case nil
                                (beads-monitor-subscribe workspace notify)
                              (error nil)))))
        (funcall fetch)
        (lambda ()
          (setq active nil)
          (when unsubscribe (funcall unsubscribe))
          (when (buffer-live-p owner) (kill-buffer owner)))))
    (vui-vstack
     (vui-text "")
     (vui-text "Commit history" :face 'bold)
     (when error-message (vui-text error-message :face 'warning))
     (cond ((not loaded) nil)
           ((null entries) (unless error-message (vui-text "No commits")))
           (t (mapcar (lambda (entry) (beads-history--row entry issue-id)) entries))))))

(provide 'beads-history)
;;; beads-history.el ends here
