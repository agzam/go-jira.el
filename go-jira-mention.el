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

(require 'json)
(require 'map)
(require 'ol)
(require 'org)
(require 'org-element)
(require 'seq)
(require 'url-util)
(require 'go-jira-comment)
(require 'go-jira-markup)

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

;;; Writing mentions

(defvar go-jira-mention--user-fetches (make-hash-table :test 'equal)
  "Processes that fetch the users assignable to an issue, by issue key.
A key stays once its fetch succeeds, so each issue's users are fetched
once a session.")

(defun go-jira-mention--candidates ()
  "Return (LABEL TARGET NAME) for each user in `go-jira-mention--names'.
LABEL is the name, followed by the target when users share the name.
Sorted by name, which puts users who share one next to each other."
  (let ((users (sort (map-pairs go-jira-mention--names)
                     (lambda (a b) (string< (cdr a) (cdr b))))))
    (seq-mapn (pcase-lambda (`(,target . ,name) before after)
                (list (if (member name (list (cdr before) (cdr after)))
                          (format "%s (%s)" name target)
                        name)
                      target name))
              users (cons nil users) (append (cdr users) '(nil)))))

(defun go-jira-mention--table ()
  "Return a completion table of the users in `go-jira-mention--names'.
It reads the names on each call, so users that a fetch records while
completion runs show up.  Case does not matter."
  (completion-table-case-fold
   (lambda (string pred action)
     (if (eq action 'metadata)
         '(metadata (category . jira-user))
       (complete-with-action action (go-jira-mention--candidates) string pred)))))

(defun go-jira-mention--parse (buffer)
  "Return the JSON in BUFFER read the way go-jira reads it, or :error."
  (with-current-buffer buffer
    (goto-char (point-min))
    (condition-case nil
        (let ((json-object-type 'hash-table) (json-key-type 'symbol) (json-array-type 'list))
          (json-read))
      (error :error))))

(defun go-jira-mention--fetch-users (key)
  "Start fetching the users assignable to issue KEY, unless a fetch ran.
Return the fetch process, or nil when it cannot start.  Its sentinel
records the users, or forgets KEY on failure, so the next call retries."
  (or (gethash key go-jira-mention--user-fetches)
      (when-let* ((exe (ignore-errors (go-jira--find-exe))))
        (let ((buffer (generate-new-buffer " *go-jira-mention-users*" t)))
          (puthash
           key
           (ignore-errors
             (make-process
              :name "go-jira-mention-users" :buffer buffer :noquery t
              :command (list exe "request"
                             (format "rest/api/2/user/assignable/search?issueKey=%s&maxResults=1000"
                                     (url-hexify-string key))
                             "--method" "GET")
              :sentinel (lambda (process _event)
                          (unless (process-live-p process)
                            (let ((users (go-jira-mention--parse buffer)))
                              (if (and (zerop (process-exit-status process)) (listp users))
                                  (go-jira-mention--record-users users)
                                (remhash key go-jira-mention--user-fetches)
                                (message "go-jira: could not fetch the users of %s" key)))
                            (kill-buffer buffer)
                            (process-put process 'go-jira-mention-done t)))))
           go-jira-mention--user-fetches)))))

(defun go-jira-mention--wait (process)
  "Return once the sentinel of fetch PROCESS has run."
  ;; Waits on a process: there is no sequence to map over.
  (while (not (process-get process 'go-jira-mention-done))
    (accept-process-output process 0.1)))

(defun go-jira-mention--link (label)
  "Return the mention of the user whose candidate LABEL is, or nil."
  (when-let* ((user (assoc label (go-jira-mention--candidates))))
    (go-jira-markup-mention-link (nth 1 user) (nth 2 user))))

(defun go-jira-insert-mention ()
  "Insert a mention of a Jira user at point, picked by name.
The names are those of the users assignable to the ticket and of the
users seen in ticket buffers this session."
  (interactive)
  (barf-if-buffer-read-only)
  (when-let* ((key (and (derived-mode-p 'org-mode) (org-entry-get nil "ISSUE_KEY" t)))
              (process (go-jira-mention--fetch-users key)))
    (go-jira-mention--wait process))
  (when (zerop (hash-table-count go-jira-mention--names))
    (user-error "No Jira users known yet"))
  (when-let* ((link (go-jira-mention--link
                     (completing-read "Mention: " (go-jira-mention--table) nil t))))
    (insert link)))

(defun go-jira-mention--name-start ()
  "Return where the name after an @ before point starts, or nil.
The @ has to start a word outside code and links, so an email address
or a decorator in a code block starts no completion."
  (when (looking-back "\\(?:^\\|[[:space:](]\\)@\\([[:alnum:]._'-]*\\)" (line-beginning-position))
    (let ((start (match-beginning 1)))
      (unless (memq (org-element-type (org-element-context))
                    '(code verbatim link inline-src-block src-block example-block fixed-width))
        start))))

(defun go-jira-mention-completion-at-point ()
  "Complete the name of a Jira user after an @ that starts a word.
Choosing a name turns the @ and the name into a mention.  The first
completion on a ticket starts fetching the users assignable to it."
  (when-let* ((start (go-jira-mention--name-start)))
    (when-let* ((key (org-entry-get nil "ISSUE_KEY" t)))
      (go-jira-mention--fetch-users key))
    (list start (point) (go-jira-mention--table)
          :exclusive 'no
          :exit-function (lambda (label status)
                           (when-let* (((memq status '(finished sole)))
                                       (link (go-jira-mention--link label)))
                             (delete-region (1- start) (point))
                             (insert link))))))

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
