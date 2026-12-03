;;; beads-org.el --- Org links to Beads issues  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dave Beckett
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Store and follow links to issues in specific Beads workspaces.

;;; Code:

(require 'subr-x)
(require 'url-util)

(declare-function beads-show "beads-show" (id &optional workspace))
(declare-function beads-object-get "beads-core" (object key &optional default))
(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function org-link-store-props "ol" (&rest plist))
(defvar beads-workspace)
(defvar beads-show-id)
(defvar beads-show-issue)

;;;###autoload
(defun beads-org-store-link ()
  "Store a link to the issue in the current detail buffer."
  (when (and (derived-mode-p 'beads-show-mode 'beads-vui-show-mode)
             beads-show-id beads-workspace)
    (let* ((workspace (url-hexify-string
                       (encode-coding-string beads-workspace 'utf-8)))
           (id (url-hexify-string (encode-coding-string beads-show-id 'utf-8)))
           (title (and beads-show-issue
                       (beads-object-get beads-show-issue 'title)))
           (link (format "beads:%s::%s" workspace id)))
      (org-link-store-props :type "beads" :link link
                            :description (if (and (stringp title)
                                                  (not (string-empty-p title)))
                                             (concat beads-show-id " " title)
                                           beads-show-id))
      link)))

;;;###autoload
(defun beads-org-follow-link (path _argument)
  "Open the issue identified by Org link PATH.  Ignore _ARGUMENT."
  (unless (string-match "\\`\\([^:]+\\)::\\([^:]+\\)\\'" path)
    (user-error "Invalid Beads link: %s" path))
  (let* ((encoded-workspace (match-string 1 path))
         (encoded-id (match-string 2 path))
         (workspace (decode-coding-string (url-unhex-string encoded-workspace)
                                          'utf-8))
         (id (decode-coding-string (url-unhex-string encoded-id) 'utf-8)))
    (unless (file-name-absolute-p workspace)
      (user-error "Beads link workspace is not absolute: %s" workspace))
    (beads-show id workspace)))

;;;###autoload
(with-eval-after-load 'org
  (org-link-set-parameters "beads" :follow #'beads-org-follow-link
                           :store #'beads-org-store-link))

(provide 'beads-org)
;;; beads-org.el ends here
