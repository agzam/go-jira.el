;;; go-jira-comment-tests.el --- Tests for go-jira-comment -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2024 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Keywords: tools jira
;; Homepage: https://github.com/agzam/go-jira.el
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for comment identity: the property drawer, the heading link, and
;;  the body boundary that keeps drawer text out of Jira.
;;
;;; Code:

(require 'buttercup)
(require 'org)

(load-file "go-jira-comment.el")

(defconst go-jira-comment-test--base-url
  "https://example.atlassian.net/browse/SAC-123")

(defun go-jira-comment-test--render (&rest args)
  "Render a comment heading with ARGS and return the buffer text."
  (with-temp-buffer
    (org-mode)
    (apply #'go-jira-comment-insert-heading args)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun go-jira-comment-test--links-on-first-line ()
  "Return (LINK-COUNT . TEXT-AFTER-LAST-LINK) for the first line of the buffer."
  (goto-char (point-min))
  (let ((count 0)
        (tail ""))
    (save-restriction
      (narrow-to-region (line-beginning-position) (line-end-position))
      (org-element-map (org-element-parse-buffer) 'link
        (lambda (link)
          (setq count (1+ count))
          (setq tail (buffer-substring-no-properties
                      (org-element-property :end link)
                      (point-max))))))
    (cons count tail)))

;;; Tests: heading rendering

(describe "go-jira-comment-insert-heading"
  (it "records the comment ID in a property drawer"
    (expect (go-jira-comment-test--render
             3 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211639" nil
             go-jira-comment-test--base-url)
            :to-match ":JIRA_COMMENT_ID: 1211639"))

  (it "records the parent ID for a reply"
    (expect (go-jira-comment-test--render
             4 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211640" "1211639"
             go-jira-comment-test--base-url)
            :to-match ":JIRA_PARENT_ID: 1211639"))

  (it "omits the parent property for a top-level comment"
    (expect (go-jira-comment-test--render
             3 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211639" nil
             go-jira-comment-test--base-url)
            :not :to-match ":JIRA_PARENT_ID:"))

  (it "omits the parent property rather than writing it empty"
    ;; A failed parent lookup used to write `:JIRA_PARENT_ID: ', which now
    ;; reads as a reply to nothing.
    (expect (go-jira-comment-test--render
             4 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211640" ""
             go-jira-comment-test--base-url)
            :not :to-match ":JIRA_PARENT_ID:"))

  (it "keeps the comment ID when no base URL is available"
    ;; Board mode has no fallback for a missing base URL, so the heading
    ;; renders without a link and the drawer is the only identity record.
    (let ((text (go-jira-comment-test--render
                 3 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211639" nil nil)))
      (expect text :to-match ":JIRA_COMMENT_ID: 1211639")
      (expect text :not :to-match "\\[\\[")))

  (it "keeps the comment ID when Jira reports no creation time"
    (let ((text (go-jira-comment-test--render
                 3 "Ag Ibragimov" nil "1211639" nil
                 go-jira-comment-test--base-url)))
      (expect text :to-match ":JIRA_COMMENT_ID: 1211639")))

  (it "falls back to Unknown for a missing author"
    (expect (go-jira-comment-test--render
             3 nil "2026-09-02T14:14:00.000+0200" "1211639" nil
             go-jira-comment-test--base-url)
            :to-match "^\\*\\*\\* Unknown - ")))

;;; Tests: the heading link parses

(describe "the rendered comment heading"
  (it "parses as exactly one link with nothing trailing"
    ;; A bracketed timestamp inside the link description truncates it at the
    ;; first "]]" and leaves a stray bracket behind.
    (with-temp-buffer
      (org-mode)
      (go-jira-comment-insert-heading
       3 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211639" nil
       go-jira-comment-test--base-url)
      (let ((result (go-jira-comment-test--links-on-first-line)))
        (expect (car result) :to-equal 1)
        (expect (cdr result) :to-equal ""))))

  (it "links to the comment anchor"
    (expect (go-jira-comment-test--render
             3 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211639" nil
             go-jira-comment-test--base-url)
            :to-match "focusedCommentId=1211639")))

;;; Tests: reading identity back

(describe "go-jira-comment-id-at"
  (it "reads the ID from the drawer"
    (with-temp-buffer
      (insert "* C\n:PROPERTIES:\n:JIRA_COMMENT_ID: 456\n:END:\nbody\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-id-at) :to-equal "456")))

  (it "prefers the drawer over a stale anchor in the heading"
    (with-temp-buffer
      (insert "* C - [[https://x?focusedCommentId=999][ts]]\n"
              ":PROPERTIES:\n:JIRA_COMMENT_ID: 456\n:END:\nbody\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-id-at) :to-equal "456")))

  (it "falls back to the heading anchor when there is no drawer"
    ;; Buffers rendered before comments carried a drawer must still edit.
    (with-temp-buffer
      (insert "* C - [[https://x?focusedCommentId=789][ts]]\nbody\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-id-at) :to-equal "789")))

  (it "returns nil for a comment with neither"
    (with-temp-buffer
      (insert "* New comment\nbody\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-id-at) :to-be nil))))

(describe "go-jira-comment-parent-id-at"
  (it "reads the parent ID from the drawer"
    (with-temp-buffer
      (insert "* R\n:PROPERTIES:\n:JIRA_PARENT_ID: 456\n:END:\nbody\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-parent-id-at) :to-equal "456")))

  (it "returns nil for a heading without the property"
    (with-temp-buffer
      (insert "* A heading inside a comment body\nbody\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-parent-id-at) :to-be nil)))

  (it "reads the heading at POS rather than the one at point, and leaves point"
    (with-temp-buffer
      (insert "* C\nbody\n* R\n:PROPERTIES:\n:JIRA_PARENT_ID: 456\n:END:\nreply\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-parent-id-at (save-excursion (search-forward "* R") (point)))
              :to-equal "456")
      (expect (point) :to-equal (point-min)))))

;;; Tests: the body boundary

(describe "go-jira-comment-body-start"
  (it "starts the body after the property drawer"
    (with-temp-buffer
      (insert "* C\n:PROPERTIES:\n:JIRA_COMMENT_ID: 456\n:END:\nbody text\n")
      (org-mode)
      (goto-char (point-min))
      (let ((start (go-jira-comment-body-start (org-element-at-point))))
        (expect (buffer-substring-no-properties start (point-max))
                :to-equal "body text\n"))))

  (it "starts the body at the first line when there is no drawer"
    (with-temp-buffer
      (insert "* C\nbody text\n")
      (org-mode)
      (goto-char (point-min))
      (let ((start (go-jira-comment-body-start (org-element-at-point))))
        (expect (buffer-substring-no-properties start (point-max))
                :to-equal "body text\n"))))

  (it "returns nil for a heading with no contents"
    (with-temp-buffer
      (insert "* C\n")
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-body-start (org-element-at-point)) :to-be nil))))

;;; Tests: writing to Jira

(describe "go-jira-comment write requests"
  (let (captured output exit-code orig-call orig-exe)
    (before-each
      (setq captured nil output "{}" exit-code 0
            orig-call (symbol-function 'call-process)
            orig-exe (and (fboundp 'go-jira--find-exe)
                          (symbol-function 'go-jira--find-exe)))
      (fset 'go-jira--find-exe (lambda (&optional _e) "jira"))
      (fset 'call-process
            (lambda (_program &optional _infile _destination _display &rest args)
              (setq captured args)
              (unless (string-empty-p output) (insert output))
              exit-code)))
    (after-each
      (fset 'call-process orig-call)
      (if orig-exe
          (fset 'go-jira--find-exe orig-exe)
        (fmakunbound 'go-jira--find-exe)))

    (it "POSTs a new comment to the comment endpoint"
      (setq output "{\"id\":\"1211651\"}")
      (expect (gethash 'id (go-jira-comment-post "SAC-123" "hello")) :to-equal "1211651")
      (expect captured :to-equal
              '("request" "rest/api/2/issue/SAC-123/comment"
                "{\"body\":\"hello\"}" "--method" "POST")))

    (it "returns the comment Jira reports, author and creation time included"
      (setq output (concat "{\"id\":\"1211651\",\"created\":\"2026-09-02T14:14:00.000+0200\","
                           "\"author\":{\"displayName\":\"Ag Ibragimov\"}}"))
      (let ((comment (go-jira-comment-post "SAC-123" "hello")))
        (expect (gethash 'created comment) :to-equal "2026-09-02T14:14:00.000+0200")
        (expect (gethash 'displayName (gethash 'author comment)) :to-equal "Ag Ibragimov")))

    (it "returns nil when Jira answers with no JSON object"
      (setq output "[1]")
      (expect (go-jira-comment-post "SAC-123" "hello") :to-be nil))

    (it "POSTs a reply with a numeric parentId"
      ;; Jira rejects a string here, so the ID read back from the drawer has
      ;; to be converted.
      (setq output "{\"id\":\"1211652\"}")
      (go-jira-comment-post "SAC-123" "hello" "1211639")
      (expect (nth 2 captured) :to-equal
              "{\"body\":\"hello\",\"parentId\":1211639}"))

    (it "omits parentId for a top-level comment"
      (setq output "{\"id\":\"1\"}")
      (go-jira-comment-post "SAC-123" "hello" "")
      (expect (nth 2 captured) :not :to-match "parentId"))

    (it "PUTs an edit to the comment's own endpoint"
      (setq output "{\"id\":\"456\"}")
      (expect (go-jira-comment-put "SAC-123" "456" "edited") :to-be t)
      (expect captured :to-equal
              '("request" "rest/api/2/issue/SAC-123/comment/456"
                "{\"body\":\"edited\"}" "--method" "PUT")))

    (it "accepts a comment whose text mentions an error"
      ;; The old check matched "error" anywhere in the output, and the
      ;; response echoes the comment body back.
      (setq output "{\"id\":\"1\",\"body\":\"the job failed with an error\"}")
      (expect (gethash 'id (go-jira-comment-post "SAC-123" "the job failed with an error"))
              :to-equal "1"))

    (it "signals when Jira reports errorMessages"
      (setq output "{\"errorMessages\":[\"Comment body can not be empty!\"],\"errors\":{}}")
      (expect (go-jira-comment-post "SAC-123" "") :to-throw 'error))

    (it "signals on a non-zero exit code"
      (setq exit-code 1 output "")
      (expect (go-jira-comment-post "SAC-123" "hello") :to-throw 'error))))

(describe "go-jira-comment--browse-url"
  (it "takes the host from the REST URL of a comment"
    (expect (go-jira-comment--browse-url
             "https://example.atlassian.net/rest/api/2/issue/682529/comment/1359106" "SAC-123")
            :to-equal go-jira-comment-test--base-url))

  (it "keeps the context path of a Jira served below the host"
    (expect (go-jira-comment--browse-url "https://host/jira/rest/api/2/issue/1/comment/2" "SAC-123")
            :to-equal "https://host/jira/browse/SAC-123"))

  (it "keeps a context path named rest, as the renderers do"
    ;; The smallest case the browse URL property found.
    (expect (go-jira-comment--browse-url
             "https://example.atlassian.net/rest/rest/api/2/issue/1/comment/1" "SAC-1")
            :to-equal "https://example.atlassian.net/rest/browse/SAC-1"))

  (it "returns nil without a REST URL or a key"
    (expect (go-jira-comment--browse-url nil "SAC-123") :to-be nil)
    (expect (go-jira-comment--browse-url "https://host/browse/SAC-1" "SAC-123") :to-be nil)
    (expect (go-jira-comment--browse-url "https://host/rest/api/2/issue/1" nil) :to-be nil)))

(defun go-jira-comment-test--posted (id &rest fields)
  "Return comment ID as Jira reports a post, with FIELDS overriding the defaults.
FIELDS is a plist of :author, :created and :self."
  (let ((comment (make-hash-table :test 'eq))
        (author (make-hash-table :test 'eq))
        (name (if (plist-member fields :author) (plist-get fields :author) "Ag Ibragimov")))
    (puthash 'displayName name author)
    (puthash 'id id comment)
    (puthash 'author (and name author) comment)
    (puthash 'created (if (plist-member fields :created) (plist-get fields :created)
                        "2026-09-02T14:14:00.000+0200")
             comment)
    (puthash 'self (if (plist-member fields :self) (plist-get fields :self)
                     (format "https://example.atlassian.net/rest/api/2/issue/10/comment/%s" id))
             comment)
    comment))

(defun go-jira-comment-test--record (text comment &optional point-at)
  "Record COMMENT on the draft that starts TEXT, and return the buffer text.
Point starts after POINT-AT, a string in TEXT, and the result is a cons of
the text and the text from point to the end of its line."
  (with-temp-buffer
    (insert text)
    (org-mode)
    (goto-char (point-min))
    (let ((marker (point-marker)))
      (when point-at (search-forward point-at))
      (go-jira-comment-record marker "SAC-123" comment)
      (cons (buffer-substring-no-properties (point-min) (point-max))
            (buffer-substring-no-properties (point) (line-end-position))))))

(describe "go-jira-comment-record"
  (it "gives a posted draft the heading and drawer a refresh renders"
    (expect (car (go-jira-comment-test--record
                  "*** New comment\nbody text\n" (go-jira-comment-test--posted "1211651")))
            :to-equal
            (concat (go-jira-comment-test--render
                     3 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211651" nil
                     go-jira-comment-test--base-url)
                    "body text\n")))

  (it "links the heading to the comment on the issue it was posted to"
    (expect (car (go-jira-comment-test--record
                  "*** New comment\nbody text\n" (go-jira-comment-test--posted "1211651")))
            :to-match (regexp-quote "[[https://example.atlassian.net/browse/SAC-123?focusedCommentId=1211651")))

  (it "keeps a reply's parent, written after the ID as the renderer writes it"
    (expect (car (go-jira-comment-test--record
                  "**** New comment\n:PROPERTIES:\n:JIRA_PARENT_ID: 1211639\n:END:\nreply text\n"
                  (go-jira-comment-test--posted "1211652")))
            :to-equal
            (concat (go-jira-comment-test--render
                     4 "Ag Ibragimov" "2026-09-02T14:14:00.000+0200" "1211652" "1211639"
                     go-jira-comment-test--base-url)
                    "reply text\n")))

  (it "leaves the body and the comments after it alone, and point where it was"
    (let ((result (go-jira-comment-test--record
                   "*** New comment\nfirst line\nsecond line\n*** Jo - x\n:PROPERTIES:\n:JIRA_COMMENT_ID: 7\n:END:\nold\n"
                   (go-jira-comment-test--posted "1211651") "first ")))
      (expect (car result) :to-match
              (regexp-quote ":END:\nfirst line\nsecond line\n*** Jo - x\n:PROPERTIES:\n:JIRA_COMMENT_ID: 7\n:END:\nold\n"))
      (expect (cdr result) :to-equal "line")))

  (it "writes no link when Jira reports no REST URL, and keeps the ID"
    (let ((text (car (go-jira-comment-test--record
                      "*** New comment\nbody\n" (go-jira-comment-test--posted "1211651" :self nil)))))
      (expect text :to-match
              "^\\*\\*\\* Ag Ibragimov - [0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9] [[:alpha:]]+ [0-9:]+$")
      (expect text :to-match "^:JIRA_COMMENT_ID: 1211651$")))

  (it "names an author Jira does not report Unknown"
    (expect (car (go-jira-comment-test--record
                  "*** New comment\nbody\n" (go-jira-comment-test--posted "1211651" :author nil)))
            :to-match "^\\*\\*\\* Unknown - "))

  (it "hides the drawer it writes, as a refresh does"
    (with-temp-buffer
      (insert "*** New comment\nbody\n")
      (org-mode)
      (go-jira-comment-record (copy-marker (point-min)) "SAC-123"
                              (go-jira-comment-test--posted "1211651"))
      (goto-char (point-min))
      (re-search-forward "^:JIRA_COMMENT_ID:")
      (expect (invisible-p (point)) :to-be-truthy)
      (re-search-forward "^body")
      (expect (invisible-p (point)) :not :to-be-truthy)))

  (it "writes into a buffer that is read-only, as a ticket view is outside an edit session"
    (with-temp-buffer
      (insert "*** New comment\nbody\n")
      (org-mode)
      (setq buffer-read-only t)
      (go-jira-comment-record (copy-marker (point-min)) "SAC-123"
                              (go-jira-comment-test--posted "1211651"))
      (goto-char (point-min))
      (expect (go-jira-comment-id-at) :to-equal "1211651")))

  (it "changes nothing when Jira reports no comment or no ID"
    (dolist (comment (list nil (make-hash-table :test 'eq)))
      (expect (car (go-jira-comment-test--record "*** New comment\nbody\n" comment))
              :to-equal "*** New comment\nbody\n"))))

;;; Tests: which thread point is in

(defconst go-jira-comment-test--thread
  "* SAC-123: Title
** Description
desc
*** A heading in the description
** Comments
*** Ag - x
:PROPERTIES:
:JIRA_COMMENT_ID: 100
:END:
comment body
**** A heading in the comment body
under it
**** Bo - y
:PROPERTIES:
:JIRA_COMMENT_ID: 101
:JIRA_PARENT_ID: 100
:END:
reply body
***** A heading in the reply body
under that
*** Old - [[https://x?focusedCommentId=200][ts]]
rendered before comments had a drawer
"
  "A thread with headings in a comment body and in a reply body.")

(describe "go-jira-comment-thread-root-id"
  (dolist (spot '(("^\\*\\*\\* Ag" "100" "a comment heading")
                  ("^comment body" "100" "a comment body")
                  ("^\\*\\*\\*\\* A heading in the comment body" "100" "a heading in a comment body")
                  ("^under it" "100" "the text under that heading")
                  ("^\\*\\*\\*\\* Bo" "100" "a reply heading")
                  ("^reply body" "100" "a reply body")
                  ("^under that" "100" "a heading in a reply body")
                  ("^rendered before" "200" "a comment that has only the heading anchor")
                  ("^\\*\\* Comments" nil "the Comments heading")
                  ("^desc" nil "the description")
                  ("^\\*\\*\\* A heading in the description" nil "a heading in the description")))
    (it (format "returns %s on %s" (or (nth 1 spot) "nil") (nth 2 spot))
      (with-temp-buffer
        (insert go-jira-comment-test--thread)
        (org-mode)
        (goto-char (point-min))
        (re-search-forward (nth 0 spot))
        (expect (go-jira-comment-thread-root-id) :to-equal (nth 1 spot)))))

  (it "returns nil before the first heading"
    (with-temp-buffer
      (insert "preamble\n" go-jira-comment-test--thread)
      (org-mode)
      (goto-char (point-min))
      (expect (go-jira-comment-thread-root-id) :to-be nil)))

  (it "finds the comment when its heading is folded out of sight"
    (with-temp-buffer
      (insert go-jira-comment-test--thread)
      (org-mode)
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Comments")
      (org-fold-hide-subtree)
      (re-search-forward "^comment body")
      (expect (go-jira-comment-thread-root-id) :to-equal "100"))))

(provide 'go-jira-comment-tests)
;;; go-jira-comment-tests.el ends here
