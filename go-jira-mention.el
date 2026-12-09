;;; go-jira-mention.el --- Jira user mentions for go-jira -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ag Ibragimov

;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Version: 0.6.0
;; Keywords: tools, jira
;; URL: https://github.com/agzam/go-jira.el
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Jira markup names a mentioned user by account ID, or by user name on Data
;; Center.  Ticket buffers show the display name in a jira-user Org link
;; instead.  Names come from the users in the issue, from earlier renders,
;; and from one request per render for the rest.

;;; Code:

(require 'map)
(require 'ol)
(require 'seq)
(require 'url-util)
(require 'go-jira-comment)

(declare-function go-jira--base-url "go-jira")

(defvar go-jira-mention--names (make-hash-table :test 'equal)
  "Display names by mention target, the text after ~ in a Jira mention.
Kept for the session: a name rarely changes, and each lookup costs a
request.")

(defun go-jira-mention--account-id (target)
  "Return the Jira Cloud account ID in mention TARGET, or nil for a user name."
  (when (string-match "\\`accountid:\\(.+\\)\\'" target)
    (match-string 1 target)))

(defun go-jira-mention--targets (text)
  "Return the targets of the mentions in Jira TEXT, a string or nil."
  (seq-keep (lambda (piece)
              (when (string-match "\\`\\([^]|\n]+\\)\\]" piece)
                (match-string 1 piece)))
            (cdr (split-string (or text "") "\\[~"))))

(defun go-jira-mention--record-users (json)
  "Record the display name of every user object in JSON, a parsed response.
A Cloud user is known by its account ID, a Data Center user by its name."
  (cond
   ((hash-table-p json)
    (when-let* ((name (gethash 'displayName json))
                (target (if-let* ((id (gethash 'accountId json)))
                            (concat "accountid:" id)
                          (gethash 'name json))))
      (puthash target name go-jira-mention--names))
    (maphash (lambda (_ value) (go-jira-mention--record-users value)) json))
   ((consp json) (mapc #'go-jira-mention--record-users json))))

(defun go-jira-mention--fetch-names (ids)
  "Record the display names of the Jira Cloud users with account IDS.
One request asks for all of them.  When it fails their mentions show the
account ID, which still sends the mention back intact."
  (when-let* ((ids)
              (response (ignore-errors
                          (go-jira-comment--request
                           "GET"
                           (format "rest/api/2/user/bulk?%s&maxResults=%d"
                                   (mapconcat (lambda (id) (concat "accountId=" (url-hexify-string id)))
                                              ids "&")
                                   (length ids)))))
              ((hash-table-p response)))
    (go-jira-mention--record-users (gethash 'values response))))

(defun go-jira-mention-names (issue)
  "Return display names by mention target for the mentions in ISSUE.
ISSUE is the parsed JSON of an issue.  Users in the issue and users seen
before are known; one request asks Jira Cloud for the rest."
  (go-jira-mention--record-users issue)
  (go-jira-mention--fetch-names
   (thread-last
     (cons (map-nested-elt issue '(fields description))
           (mapcar (lambda (comment) (map-elt comment 'body))
                   (map-nested-elt issue '(fields comment comments))))
     (seq-mapcat #'go-jira-mention--targets)
     seq-uniq
     (seq-remove (lambda (target) (gethash target go-jira-mention--names)))
     (seq-keep #'go-jira-mention--account-id)))
  go-jira-mention--names)

(defun go-jira-mention-url (target)
  "Return the URL of the Jira profile of the user mention TARGET names."
  (format "%s/secure/ViewProfile.jspa?%s"
          (go-jira--base-url)
          (if-let* ((id (go-jira-mention--account-id target)))
              (concat "accountId=" (url-hexify-string id))
            (concat "name=" (url-hexify-string target)))))

(defun go-jira-mention--follow (target &optional _arg)
  "Open the Jira profile of the user mention TARGET names."
  (browse-url (go-jira-mention-url target)))

(org-link-set-parameters "jira-user" :follow #'go-jira-mention--follow)

(provide 'go-jira-mention)
;;; go-jira-mention.el ends here

;; Local Variables:
;; package-lint-main-file: "go-jira.el"
;; End:
