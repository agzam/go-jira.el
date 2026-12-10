;;; go-jira-payload-tests.el --- Specs and properties over the Jira JSON go-jira reads -*- lexical-binding: t; -*-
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
;;  fdefs of the functions that read Jira JSON, checked on generated
;;  payloads, and properties of the board renderer and comment threading.
;;
;;; Code:

(require 'buttercup)
(require 'org)
(require 'spec-test)
(require 'test-check)
(require 'go-jira-test-specs)
(require 'go-jira-test-gen)
(require 'go-jira-board)
(require 'go-jira-status)
(require 'go-jira-assign)
(require 'go-jira-comment)
(require 'go-jira-eldoc)

(defmacro go-jira-payload-tests--read (spec)
  "Return SPEC with a generator of its values as go-jira reads them from JSON."
  `(s/with-gen ,spec (lambda () (go-jira-test-specs-gen ,spec))))

;;;; fdefs

(s/fdef go-jira--parse-issue
  :args (s/cat :issue (go-jira-payload-tests--read :jira/listed-issue))
  :ret (s/schema (:key :jira/key :summary stringp :status-id :jira/id :status-name stringp
                  :status-category-key '("new" "indeterminate" "done")
                  :assignee (s/nilable stringp) :reporter (s/nilable stringp)
                  :priority (s/nilable stringp) :sprint (s/nilable stringp)
                  :issuetype stringp :labels (s/coll-of :jira/label)))
  :fn (lambda (%)
        (let ((issue (map-nested-elt % '(:args :issue)))
              (ret (plist-get % :ret)))
          (and (equal (plist-get ret :key) (map-elt issue 'key))
               (equal (plist-get ret :summary) (map-nested-elt issue '(fields summary)))
               (equal (plist-get ret :assignee) (map-nested-elt issue '(fields assignee displayName)))))))

(s/fdef go-jira--parse-transitions
  :args (s/cat :parsed (go-jira-payload-tests--read
                        (s/select (:transitions (s/coll-of :jira/transition-option :gen-max 4))
                                  [:transitions])))
  :ret (s/coll-of (s/schema (:id :jira/id :name stringp :to-name stringp :category-key stringp)))
  :fn (lambda (%) (= (length (plist-get % :ret))
                     (length (map-nested-elt % '(:args :parsed transitions))))))

(s/fdef go-jira--parse-board-columns
  :args (s/cat :columns (go-jira-payload-tests--read (s/coll-of :jira/board-column :gen-max 4)))
  :ret (s/coll-of (s/and consp (lambda (col) (and (stringp (car col)) (seq-every-p #'stringp (cdr col))))))
  :fn (lambda (%) (equal (mapcar #'car (plist-get % :ret))
                         (mapcar (lambda (col) (map-elt col 'name)) (map-nested-elt % '(:args :columns))))))

(s/fdef go-jira--parse-assignable-users
  :args (s/cat :users (go-jira-payload-tests--read (s/coll-of :jira/assignable-user :gen-max 4)))
  :ret (s/coll-of (s/schema (:account-id :jira/account-id :display-name stringp :email (s/nilable stringp))))
  :fn (lambda (%) (= (length (plist-get % :ret)) (length (map-nested-elt % '(:args :users))))))

(s/fdef go-jira-eldoc--parse-info
  :args (s/cat :json (s/with-gen stringp
                                 (lambda () (gen/fmap #'json-encode (s/gen :jira/hovered-issue)))))
  :ret (s/nilable (s/schema (:summary stringp :status (s/nilable stringp) :category (s/nilable stringp)))))

(s/fdef go-jira-comment--timestamp
  :args (s/cat :created (s/nilable :jira/timestamp))
  :ret (s/nilable stringp)
  :fn (lambda (%)
        (or (null (map-nested-elt % '(:args :created)))
            (string-match-p "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9] [[:alpha:]]+ [0-9][0-9]:[0-9][0-9]\\'"
                            (plist-get % :ret)))))

(s/fdef go-jira--initials
  :args (s/cat :name (s/nilable :jira/line))
  :ret (s/nilable stringp)
  :fn (lambda (%) (let ((ret (plist-get % :ret))) (or (null ret) (equal ret (upcase ret))))))

(describe "go-jira's JSON readers"
  (dolist (sym '(go-jira--parse-issue go-jira--parse-transitions go-jira--parse-board-columns
                 go-jira--parse-assignable-users go-jira-eldoc--parse-info
                 go-jira-comment--timestamp go-jira--initials))
    (it (format "meets the fdef of %s" sym)
      (stest/checking sym '(:spec-test-check/opts (:num-tests 100))))))

;;;; Properties

(describe "The board renderer"
  (it "writes a listed issue as a heading and a drawer that hold its values"
    (tc/checking "board issue" 100 [issue (go-jira-test-specs-gen :jira/listed-issue)]
      (with-temp-buffer
        (org-mode)
        (go-jira--insert-issue (go-jira--parse-issue issue))
        (goto-char (point-min))
        (let ((fields (map-elt issue 'fields)))
          ;; An edit sends back the title it reads here.
          (expect (go-jira-edit--extract-title (list :start (point-min)))
                  :to-equal (map-elt fields 'summary))
          (expect (org-entry-get nil "ISSUE_KEY") :to-equal (map-elt issue 'key))
          (expect (org-entry-get nil "ASSIGNEE")
                  :to-equal (or (map-nested-elt fields '(assignee displayName)) "Unassigned"))
          (expect (org-entry-get nil "ISSUETYPE") :to-equal (map-nested-elt fields '(issuetype name)))))))

  (it "shows a description that an edit reads back as it was converted"
    (tc/checking "board description" 25 [jira go-jira-test-gen-jira]
      (let ((buf (go-jira--build-board-buffer
                  '(:id 1 :name "Description" :columns (("Open" "1")))
                  (list '(:key "SAC-1" :summary "Title" :status-id "1" :status-name "Open")))))
        (unwind-protect
            (cl-letf (((symbol-function 'go-jira--download-attachments-async) #'ignore))
              ;; A section after the description, where the edit has to stop.
              (go-jira--insert-issue-content "SAC-1" (list :description jira) "SAC-2: A subtask" nil buf)
              (with-current-buffer buf
                (goto-char (point-min))
                (re-search-forward "^\\*\\* SAC-1: ")
                (expect (go-jira-edit--extract-description (go-jira-edit--get-ticket-context))
                        :to-equal (string-trim (or (go-jira-markup-to-org jira) "")))))
          (kill-buffer buf))))))

(describe "Comment threading"
  (it "shows every comment once, and each reply after its parent"
    (tc/checking "threading" 100
                 [comments (go-jira-test-specs-gen
                            (s/coll-of (s/select :jira/comment [:id :body :created]) :min-count 1 :gen-max 6))
                  picks (gen/vector gen/nat 6)]
      ;; Comment I gets id I, and its pick makes it a reply to an earlier
      ;; comment, a top-level comment, or a reply to a comment the list lacks.
      (seq-do-indexed (lambda (c i) (puthash 'id (number-to-string i) c)) comments)
      (let* ((parents (make-hash-table :test 'equal))
             (_ (seq-do-indexed (lambda (_c i)
                                  (let ((pick (mod (aref picks i) (+ i 2))))
                                    (cond ((< pick i) (puthash (number-to-string i) (number-to-string pick)
                                                               parents))
                                          ((= pick (1+ i)) (puthash (number-to-string i) "missing" parents)))))
                                comments))
             (threaded (go-jira--thread-comments comments parents))
             (ids (mapcar (lambda (entry) (gethash 'id (car entry))) threaded)))
        (expect (sort (copy-sequence ids) #'string<)
                :to-equal (sort (mapcar (lambda (c) (gethash 'id c)) comments) #'string<))
        (dolist (entry threaded)
          (when (cdr entry)
            (let ((parent (gethash (gethash 'id (car entry)) parents)))
              (expect (seq-position ids parent) :to-be-less-than
                      (seq-position ids (gethash 'id (car entry)))))))))))

(describe "A posted draft"
  (it "takes the heading and drawer the renderer writes for Jira's answer, and keeps its body"
    (tc/checking "posted draft" 100
                 [posted (go-jira-test-specs-gen :jira/posted-comment)
                  key (s/gen :jira/key)
                  parent (gen/one-of (list (gen/return nil) (s/gen :jira/id)))
                  level (gen/choose 3 5)
                  body (s/gen :jira/line)]
      (with-temp-buffer
        (org-mode)
        (insert "* Above\n")
        (go-jira-comment-insert-draft level parent)
        (insert body)
        (let ((draft (save-excursion (org-back-to-heading t) (point-marker)))
              (id (gethash 'id posted))
              ;; The generated REST URLs all name this host.
              (base-url (format "https://example.atlassian.net/browse/%s" key)))
          (go-jira-comment-record draft key posted)
          (expect (buffer-substring-no-properties (point-min) draft) :to-equal "* Above\n")
          (expect (buffer-substring-no-properties draft (point-max))
                  :to-equal (concat (with-temp-buffer
                                      (go-jira-comment-insert-heading
                                       level (map-nested-elt posted '(author displayName))
                                       (gethash 'created posted) id parent base-url)
                                      (buffer-string))
                                    body "\n\n"))
          (goto-char draft)
          (expect (buffer-substring-no-properties (point) (line-end-position))
                  :to-match (regexp-quote (format "[[%s?focusedCommentId=%s&" base-url id)))
          (expect (go-jira-comment-id-at) :to-equal id)
          (expect (go-jira-comment-parent-id-at) :to-equal parent))))))

(describe "The browse URL of a posted comment"
  (it "is the issue's page on the Jira the comment's REST URL names, context path included"
    (tc/checking "browse URL" 100
                 [base (gen/fmap (lambda (parts)
                                   (concat (aref parts 0)
                                           (mapconcat (lambda (segment) (concat "/" segment)) (aref parts 1) "")))
                                 (gen/tuple (gen/elements '("https://example.atlassian.net" "https://jira.example.com"
                                                            "http://localhost:8080"))
                                            (gen/vector (gen/elements '("jira" "rest" "restful" "rest-api" "browse"))
                                                        0 3)))
                  issue (gen/choose 1 999999)
                  comment (gen/choose 1 999999)
                  key (s/gen :jira/key)]
      (expect (go-jira-comment--browse-url
               (format "%s/rest/api/2/issue/%d/comment/%d" base issue comment) key)
              :to-equal (format "%s/browse/%s" base key)))))

(defun go-jira-payload-tests--thread-lines (comments)
  "Return the lines of a ticket holding COMMENTS, each as (TEXT . THREAD-ROOT).
A comment is [KIND DEPTHS REPLIES]: KIND is drawer, anchor or draft, DEPTHS
the levels of headings in its body below its own, and REPLIES one such
vector of depths per reply."
  (append
   (mapcar (lambda (line) (cons line nil))
           '("* SAC-1: Title" "** Description" "desc" "*** A heading in the description" "text"
             "** Comments"))
   (seq-mapcat
    (pcase-lambda (`(,i . [,kind ,depths ,replies]))
      (let* ((id (number-to-string (+ 100 i)))
             (root (unless (eq kind 'draft) id)))
        (mapcar (lambda (line) (cons line root))
                (append
                 (pcase kind
                   ('drawer (list "*** Ann - c" ":PROPERTIES:" (concat ":JIRA_COMMENT_ID: " id) ":END:"))
                   ('anchor (list (format "*** Ann - [[https://x?focusedCommentId=%s][ts]]" id)))
                   (_ (list "*** New comment")))
                 '("comment body")
                 (seq-mapcat (lambda (depth) (list (concat (make-string (+ 3 depth) ?*) " Body heading") "under it"))
                             depths)
                 (unless (eq kind 'draft)
                   (seq-mapcat
                    (pcase-lambda (`(,j . ,reply-depths))
                      (append (list "**** Bo - r" ":PROPERTIES:" (format ":JIRA_COMMENT_ID: %s%d" id j)
                                    (concat ":JIRA_PARENT_ID: " id) ":END:" "reply body")
                              (seq-mapcat (lambda (depth)
                                            (list (concat (make-string (+ 4 depth) ?*) " Reply heading") "under that"))
                                          reply-depths)))
                    (seq-map-indexed (lambda (reply j) (cons j reply)) replies)))))))
    (seq-map-indexed (lambda (comment i) (cons i comment)) comments))))

(describe "The thread point is in"
  (it "is the comment of the line, from a body heading at any depth too, and nil outside comments"
    (tc/checking "thread root" 100
                 [comments (gen/vector (gen/tuple (gen/elements '(drawer anchor draft))
                                                  (gen/vector (gen/choose 1 3) 0 3)
                                                  (gen/vector (gen/vector (gen/choose 1 2) 0 2) 0 2))
                                       1 3)]
      (let ((lines (go-jira-payload-tests--thread-lines comments)))
        (with-temp-buffer
          (insert (mapconcat #'car lines "\n") "\n")
          (org-mode)
          (seq-do-indexed (lambda (entry n)
                            (goto-char (point-min))
                            (forward-line n)
                            (expect (cons (car entry) (go-jira-comment-thread-root-id))
                                    :to-equal entry))
                          lines))))))

(describe "Cases the payload properties found"
  (it "reads a title ending in a word between colons, which Org reads as a tag"
    (with-temp-buffer
      (org-mode)
      (insert "** SAC-1: Deploy :tada:\n")
      (expect (go-jira-edit--extract-title (list :start (point-min))) :to-equal "Deploy :tada:")))

  (it "reads the key and title of an issue whose project key has a digit"
    (with-temp-buffer
      (insert "* To Do\n** X1-7: Fix it\n")
      (org-mode)
      (setq major-mode 'go-jira-board-view-mode)
      (let ((context (go-jira-edit--get-ticket-context)))
        (expect (plist-get context :key) :to-equal "X1-7")
        (expect (go-jira-edit--extract-title context) :to-equal "Fix it"))))

  (it "shows a reply to a comment missing from the list, and a reply to a reply"
    (let ((comments (mapcar (lambda (id) (let ((c (make-hash-table :test 'equal))) (puthash 'id id c) c))
                            '("1" "2" "3" "4")))
          (parents (make-hash-table :test 'equal)))
      (puthash "2" "1" parents)
      (puthash "3" "2" parents)
      (puthash "4" "9" parents)
      (expect (mapcar (lambda (entry) (cons (gethash 'id (car entry)) (cdr entry)))
                      (go-jira--thread-comments comments parents))
              :to-equal '(("4") ("1") ("2" . t) ("3" . t))))))

(provide 'go-jira-payload-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; go-jira-payload-tests.el ends here
