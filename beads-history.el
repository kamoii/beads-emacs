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

(defvar-local beads-history--limits nil
  "ワークスペースとissueごとの履歴表示件数。")

(defvar-local beads-history--show-more-function nil
  "現在の履歴の表示件数を増やす関数。")

(defun beads-history-show-more ()
  "現在のコミット履歴をさらに表示する。"
  (interactive)
  (if beads-history--show-more-function
      (funcall beads-history--show-more-function)
    (user-error "表示できるコミット履歴がありません")))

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
    (list "sql" "SELECT * FROM dolt_log ORDER BY date DESC, commit_hash DESC" "--json")))

(defun beads-history--request (arguments callback error-callback workspace buffer)
  "Request ARGUMENTS in WORKSPACE using BUFFER and invoke callbacks."
  (beads-command-async beads-br-executable arguments callback error-callback workspace buffer))

(vui-defcomponent beads-history (workspace &optional issue-id refresh-token)
  :state ((entries (cdr (beads-history--cached workspace issue-id)))
          (loaded (and (beads-history--cached workspace issue-id) t))
          (error-message nil)
          (limit (or (and beads-history--limits
                          (gethash (list workspace issue-id) beads-history--limits))
                     (if issue-id 10 20))))
  :render
  (let ((more (vui-async-callback ()
                (let* ((key (list workspace issue-id))
                       (size (if issue-id 10 20))
                       (current (or (and beads-history--limits
                                         (gethash key beads-history--limits)) size))
                       (history (cdr (beads-history--cached workspace issue-id))))
                  (if (<= (length history) current)
                      (message "これ以上のコミット履歴はありません")
                    (unless beads-history--limits
                      (setq-local beads-history--limits (make-hash-table :test #'equal)))
                    (puthash key (+ current size) beads-history--limits)
                    (vui-set-state :limit (+ current size))))))
        (ok (vui-async-callback (json)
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
    (vui-use-effect (workspace issue-id)
      (setq-local beads-history--show-more-function more)
      (lambda ()
        (when (eq beads-history--show-more-function more)
          (setq beads-history--show-more-function nil))))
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
           (t (vui-vstack
               (mapcar (lambda (entry) (beads-history--row entry issue-id))
                       (seq-take entries limit))
               (when (> (length entries) limit)
                 (vui-button "Type + to show more history"
                   :no-decoration t :face 'shadow :on-click more))))))))

(provide 'beads-history)
;;; beads-history.el ends here
