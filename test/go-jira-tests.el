;;; go-jira-tests.el --- Tests of go-jira.el itself -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/go-jira.el
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  The other test files fake go-jira when it is not loaded yet, so this
;;  one runs in a batch Emacs of its own, the second run of make test.
;;
;;; Code:

(require 'buttercup)
(require 'spec)
(require 'test-check)
(require 'go-jira-test-gen)
(require 'go-jira-test-specs)
(require 'go-jira)

(defun go-jira-tests--view (issue parents &optional users)
  "Render ISSUE, read from JSON, with `go-jira-view-ticket'.
PARENTS maps comment ids to parent ids, as the comment endpoint does, and
USERS is the parsed answer of the user lookup.  Returns the view's buffer
and the messages the render wrote."
  (let ((issue-json (json-encode issue))
        (comments-json (json-encode
                        (list :comments (vconcat (mapcar (lambda (p) (list :id (car p) :parentId (cdr p)))
                                                         parents)))))
        (messages nil))
    (cl-letf (((symbol-function 'go-jira--find-exe) (lambda (&optional _) "jira"))
              ((symbol-function 'shell-command-to-string)
               (lambda (cmd)
                 (cond ((string-match-p "/comment'" cmd) comments-json)
                       ((string-match-p " view " cmd) issue-json)
                       (t ""))))
              ((symbol-function 'go-jira-comment--request) (lambda (&rest _) users))
              ((symbol-function 'go-jira--download-attachments-async) #'ignore)
              ((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'select-window) #'ignore)
              ((symbol-function 'message) (lambda (&rest args) (push (apply #'format args) messages))))
      (go-jira-view-ticket (gethash 'key issue)))
    (list (get-buffer (format "*Jira: %s*" (gethash 'key issue))) messages)))

(defun go-jira-tests--drawer-line (name)
  "Return the value of drawer line NAME in the current buffer.
Org reads :TODO: and :PRIORITY: as its special properties, not the drawer's."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward (format "^:%s: \\(.*\\)$" name) nil t)
      (match-string-no-properties 1))))

(defun go-jira-tests--edit-title (title)
  "Replace the title of the ticket view, submit, and return the payload."
  (let ((sent nil)
        (encode (symbol-function 'json-encode)))
    (cl-letf (((symbol-function 'json-encode) (lambda (obj) (setq sent obj) (funcall encode obj)))
              ((symbol-function 'call-process) (lambda (&rest _) 0))
              ((symbol-function 'go-jira--find-exe) (lambda (&optional _) "jira"))
              ((symbol-function 'message) #'ignore))
      (goto-char (point-min))
      (go-jira-edit)
      (let ((inhibit-read-only t))
        (re-search-forward ": ")
        (delete-region (point) (line-end-position))
        (insert title))
      (go-jira-edit-submit))
    sent))

(describe "The ticket view"
  (it "shows an issue as a heading, a drawer, its description and comments, and edits its title alone"
    (tc/checking "ticket view" 20
                 [issue (go-jira-test-specs-gen :jira/viewed-issue)
                  description (gen/one-of (list (gen/elements '(nil "")) go-jira-test-gen-jira))
                  bodies (gen/vector (gen/frequency (list (list 1 (gen/return ""))
                                                          (list 6 go-jira-test-gen-jira)))
                                     4)
                  picks (gen/vector gen/nat 4)]
      (let* ((cache (make-hash-table :test 'equal))
             (convert (symbol-function 'go-jira-markup-to-org))
             (fields (gethash 'fields issue))
             (comments (map-nested-elt fields '(comment comments)))
             (ids (seq-map-indexed (lambda (_ i) (number-to-string (1+ i))) comments))
             ;; Comment I is a reply to an earlier one, top-level, or a reply
             ;; to a comment Jira does not list, as its pick says.
             (parents (seq-keep (lambda (i)
                                  (let ((pick (mod (aref picks i) (+ i 2))))
                                    (cond ((< pick i) (cons (nth i ids) (nth pick ids)))
                                          ((= pick (1+ i)) (cons (nth i ids) "999999")))))
                                (number-sequence 0 (1- (length comments))))))
        (puthash 'description description fields)
        (seq-do-indexed (lambda (c i)
                          (puthash 'id (nth i ids) c)
                          (puthash 'body (aref bodies i) c))
                        comments)
        ;; Pandoc runs once per text: the expectations reuse the render's conversions.
        (cl-letf (((symbol-function 'go-jira-markup-to-org)
                   (lambda (text) (with-memoization (gethash text cache) (funcall convert text)))))
          (pcase-let ((`(,buf ,messages) (go-jira-tests--view issue parents)))
            (unwind-protect
                (with-current-buffer buf
                  (expect (seq-filter (lambda (m) (string-prefix-p "Failed" m)) messages) :to-equal nil)
                  (expect major-mode :to-be 'go-jira-view-mode)
                  (goto-char (point-min))
                  (expect (buffer-substring-no-properties (point) (line-end-position))
                          :to-equal (format "* %s: %s" (gethash 'key issue) (or (gethash 'summary fields) "")))
                  (expect (org-entry-get nil "ISSUE_KEY") :to-equal (gethash 'key issue))
                  (expect (go-jira-tests--drawer-line "TODO")
                          :to-equal (or (map-nested-elt fields '(status name)) ""))
                  (expect (org-entry-get nil "ASSIGNEE")
                          :to-equal (or (map-nested-elt fields '(assignee displayName)) "Unassigned"))
                  (expect (org-entry-get nil "REPORTER")
                          :to-equal (or (map-nested-elt fields '(reporter displayName)) ""))
                  (expect (go-jira-tests--drawer-line "PRIORITY")
                          :to-equal (or (map-nested-elt fields '(priority name)) ""))
                  (expect (org-entry-get nil "SPRINT") :to-equal (or (map-nested-elt fields '(sprint name)) ""))
                  (expect (org-entry-get nil "ISSUETYPE")
                          :to-equal (or (map-nested-elt fields '(issuetype name)) ""))
                  (let ((org (go-jira-markup-to-org description)))
                    (expect (and (save-excursion (re-search-forward "^\\*\\* Description$" nil t)) t)
                            :to-be (and org t))
                    (expect (go-jira-edit--extract-description) :to-equal (string-trim (or org ""))))
                  (let ((extracted (go-jira-edit--extract-comments)))
                    (expect (mapcar (lambda (c) (plist-get c :id)) extracted)
                            :to-have-same-items-as
                            (seq-keep (lambda (c) (unless (string-empty-p (gethash 'body c)) (gethash 'id c)))
                                      comments))
                    (dolist (c extracted)
                      (let* ((body (gethash 'body (seq-find (lambda (x) (equal (gethash 'id x) (plist-get c :id)))
                                                            comments)))
                             (parent (cdr (assoc (plist-get c :id) parents))))
                        ;; Plain text goes in as it is, markup through pandoc.
                        (expect (member (plist-get c :body)
                                        (list (string-trim body) (string-trim (or (go-jira-markup-to-org body) ""))))
                                :to-be-truthy)
                        (expect (plist-get c :parent-id) :to-equal (and (member parent ids) parent)))))
                  (expect (go-jira-tests--edit-title "Edited title")
                          :to-equal '(:fields (:summary "Edited title"))))
              (kill-buffer buf))))))))

(defun go-jira-tests--comment-meta (id)
  "Return the heading and drawer of comment ID in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (format "^:%s: %s$" go-jira-comment-id-property id))
    (org-back-to-heading t)
    (buffer-substring-no-properties (point) (save-excursion (org-end-of-meta-data) (point)))))

(describe "A comment posted from the ticket view"
  (it "shows the heading and drawer a refresh renders, as a comment or as a reply"
    (tc/checking "posted from the view" 20
                 [issue (go-jira-test-specs-gen :jira/viewed-issue)
                  posted (go-jira-test-specs-gen :jira/posted-comment)
                  pick gen/nat]
      (let* ((key (gethash 'key issue))
             (fields (gethash 'fields issue))
             (comments (map-nested-elt fields '(comment comments)))
             (ids (seq-map-indexed (lambda (_ i) (number-to-string (1+ i))) comments))
             ;; Point goes in the comment PICK names, or on the ticket heading.
             (target (nth (mod pick (1+ (length comments))) ids))
             (id "888888"))
        (puthash 'description nil fields)
        (seq-do-indexed (lambda (c i) (puthash 'id (nth i ids) c) (puthash 'body "words" c)) comments)
        (puthash 'id id posted)
        (puthash 'body "posted words" posted)
        (puthash 'self (format "%s/comment/%s" (gethash 'self issue) id) posted)
        (unwind-protect
            (let ((after-post
                   (with-current-buffer (car (go-jira-tests--view issue nil))
                     (goto-char (point-min))
                     (when target
                       (re-search-forward (format "^:%s: %s$" go-jira-comment-id-property target)))
                     (cl-letf (((symbol-function 'go-jira-comment-post) (lambda (&rest _) posted))
                               ((symbol-function 'go-jira--find-exe) (lambda (&optional _) "jira"))
                               ((symbol-function 'message) #'ignore))
                       (go-jira-comment-add)
                       (insert "posted words")
                       (go-jira-edit-submit))
                     (go-jira-tests--comment-meta id))))
              ;; The refresh: the same issue, now holding the posted comment.
              (puthash 'comments (append comments (list posted)) (gethash 'comment fields))
              (with-current-buffer (car (go-jira-tests--view issue (and target (list (cons id target)))))
                (expect after-post :to-equal (go-jira-tests--comment-meta id))))
          (when-let* ((buf (get-buffer (format "*Jira: %s*" key))))
            (kill-buffer buf)))))))

(describe "Cases the ticket view property found"
  (it "shows an issue whose description is an empty string"
    (let* ((issue (go-jira-test-specs-parse
                   "{\"key\": \"SAC-1\", \"self\": \"https://x.atlassian.net/rest/api/2/issue/1\",
                     \"fields\": {\"summary\": \"Fix it\", \"description\": \"\"}}"))
           (result (go-jira-tests--view issue nil)))
      (unwind-protect
          (with-current-buffer (car result)
            (expect (cadr result) :to-equal nil)
            (expect major-mode :to-be 'go-jira-view-mode)
            (expect (buffer-string) :not :to-match "^\\*\\* Description"))
        (kill-buffer (car result))))))

(describe "Mentions in the ticket view"
  (before-each
    (clrhash go-jira-mention--names))

  (it "show users by name, and an edited comment sends its mention back"
    (let* ((issue (go-jira-test-specs-parse
                   "{\"key\": \"SAC-1\", \"self\": \"https://x.atlassian.net/rest/api/2/issue/1\",
                     \"fields\": {\"summary\": \"Fix it\",
                       \"reporter\": {\"accountId\": \"712020:a1\", \"displayName\": \"Ann Lee\"},
                       \"description\": \"Owner: [~accountid:712020:a1]\",
                       \"comment\": {\"comments\": [
                         {\"id\": \"10\", \"body\": \"[~accountid:b2] ok\",
                          \"author\": {\"accountId\": \"712020:a1\", \"displayName\": \"Ann Lee\"}}]}}}"))
           (users (go-jira-test-specs-parse
                   "{\"values\": [{\"accountId\": \"b2\", \"displayName\": \"Bob Roe\"}]}"))
           (buf (car (go-jira-tests--view issue nil users)))
           (sent nil))
      (unwind-protect
          (with-current-buffer buf
            (expect (buffer-string)
                    :to-match (regexp-quote "Owner: [[jira-user:accountid:712020:a1][@Ann Lee]]"))
            ;; A body with no other markup still goes through the conversion.
            (expect (buffer-string) :to-match (regexp-quote "[[jira-user:accountid:b2][@Bob Roe]] ok"))
            (cl-letf (((symbol-function 'go-jira-comment-put)
                       (lambda (_key id body) (push (cons id body) sent) t))
                      ((symbol-function 'go-jira--find-exe) (lambda (&optional _) "jira"))
                      ((symbol-function 'call-process) (lambda (&rest _) 0))
                      ((symbol-function 'message) #'ignore))
              (goto-char (point-min))
              (re-search-forward "@Bob Roe\\]\\] ok")
              (go-jira-edit)
              (let ((inhibit-read-only t))
                (insert ", thanks"))
              (go-jira-edit-submit))
            (expect sent :to-equal '(("10" . "[~accountid:b2] ok, thanks"))))
        (kill-buffer buf)))))

(describe "go-jira-view-mode-map"
  (it "drafts comments and replies on C-c M-c and leaves C-c C-r to Org"
    (expect (lookup-key go-jira-view-mode-map (kbd "C-c M-c")) :to-be 'go-jira-comment-add)
    (let ((own (copy-keymap go-jira-view-mode-map)))
      (set-keymap-parent own nil)
      (expect (lookup-key own (kbd "C-c C-r")) :to-be nil))))

(describe "go-jira.el's key lookups"
  (it "find a generated key at point and on the kill ring, and describe it once"
    (tc/checking "key in go-jira.el" 100 [key (s/gen :jira/key) offset gen/nat]
      (with-temp-buffer
        (text-mode)
        (insert "see " key ", then")
        (search-backward key)
        (forward-char (mod offset (length key)))
        (expect (go-jira--ticket-arg-or-ticket-at-point) :to-equal key)
        (let ((kill-ring (list key)))
          (expect (with-temp-buffer (go-jira--ticket-arg-or-ticket-at-point)) :to-equal key))
        (cl-letf (((symbol-function 'go-jira--summary+url) (lambda (_) '(:summary "Fix it"))))
          (go-jira-ticket->num+description)
          (expect (buffer-string) :to-equal (format "see %s - 'Fix it', then" key))
          (search-backward key)
          (go-jira-ticket->num+description)
          (expect (buffer-string) :to-equal (format "see %s - 'Fix it', then" key))))))

  (it "take no lowercase word or single letter for a key"
    (dolist (word '("F-16" "utf-8" "sac-123"))
      (with-temp-buffer
        (text-mode)
        (insert "an " word " here")
        (search-backward word)
        (forward-char 1)
        (expect (go-jira--ticket-arg-or-ticket-at-point) :to-be nil)
        (let ((kill-ring (list word)))
          (expect (with-temp-buffer (go-jira--ticket-arg-or-ticket-at-point)) :to-be nil))))))

(provide 'go-jira-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; go-jira-tests.el ends here
