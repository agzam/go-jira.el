;;; go-jira-board-tests.el --- Tests for go-jira-board -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2024 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: January 20, 2026
;; Keywords: tools jira
;; Homepage: https://github.com/agzam/go-jira.el
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for JIRA board functionality
;;
;;; Code:

(require 'buttercup)
(require 'go-jira-test-specs)

;; Mock only the minimal dependencies needed
(unless (featurep 'consult)
  (provide 'consult))

(unless (featurep 'go-jira)
  (provide 'go-jira)
  (defun go-jira--find-exe () "jira")
  (defun go-jira-view-ticket (key) nil)
  (defun go-jira-ticket->url (key) (format "https://example.com/%s" key))
  (defun go-jira--base-url () "https://example.atlassian.net"))

(unless (featurep 'go-jira-markup)
  (load-file "go-jira-markup.el"))

(unless (featurep 'go-jira-edit)
  (provide 'go-jira-edit)
  (defun go-jira-edit () nil))

(unless (featurep 'go-jira-status)
  (load-file "go-jira-status.el"))

(load-file "go-jira-board.el")

(describe "go-jira--parse-board-columns"
  (it "parses board columns with status IDs"
    (let ((columns (list
                    (let ((h (make-hash-table :test 'equal)))
                      (puthash 'name "To Do" h)
                      (puthash 'statuses
                               (list
                                (let ((s (make-hash-table :test 'equal)))
                                  (puthash 'id "1" s)
                                  s)
                                (let ((s (make-hash-table :test 'equal)))
                                  (puthash 'id "10000" s)
                                  s))
                               h)
                      h)
                    (let ((h (make-hash-table :test 'equal)))
                      (puthash 'name "Done" h)
                      (puthash 'statuses
                               (list
                                (let ((s (make-hash-table :test 'equal)))
                                  (puthash 'id "10001" s)
                                  s))
                               h)
                      h))))
      (dolist (column columns)
        (expect column :to-conform-to :jira/board-column))
      (expect (go-jira--parse-board-columns columns)
              :to-equal '(("To Do" "1" "10000")
                          ("Done" "10001"))))))

(describe "go-jira--parse-issue"
  (it "parses issue JSON into plist"
    (let ((issue (let ((h (make-hash-table :test 'equal)))
                   (puthash 'key "SAC-123" h)
                   (let ((fields (make-hash-table :test 'equal)))
                     (puthash 'summary "Test issue" fields)
                     (let ((status (make-hash-table :test 'equal))
                           (category (make-hash-table :test 'equal)))
                       (puthash 'key "indeterminate" category)
                       (puthash 'id "10000" status)
                       (puthash 'name "In Progress" status)
                       (puthash 'statusCategory category status)
                       (puthash 'status status fields))
                     (let ((assignee (make-hash-table :test 'equal)))
                       (puthash 'displayName "John Doe" assignee)
                       (puthash 'assignee assignee fields))
                     (let ((priority (make-hash-table :test 'equal)))
                       (puthash 'name "High" priority)
                       (puthash 'priority priority fields))
                     (let ((issuetype (make-hash-table :test 'equal)))
                       (puthash 'name "Bug" issuetype)
                       (puthash 'issuetype issuetype fields))
                     (puthash 'labels '("backend" "api") fields)
                     (puthash 'fields fields h))
                   h)))
      (expect issue :to-conform-to :jira/listed-issue)
      (let ((result (go-jira--parse-issue issue)))
        (expect (plist-get result :key) :to-equal "SAC-123")
        (expect (plist-get result :summary) :to-equal "Test issue")
        (expect (plist-get result :status-id) :to-equal "10000")
        (expect (plist-get result :status-name) :to-equal "In Progress")
        (expect (plist-get result :assignee) :to-equal "John Doe")
        (expect (plist-get result :priority) :to-equal "High")
        (expect (plist-get result :issuetype) :to-equal "Bug")
        (expect (plist-get result :labels) :to-equal '("backend" "api"))))))

(describe "go-jira--insert-issue assignee badge"
  (before-each
    (spy-on 'display-graphic-p :and-return-value t)
    (spy-on 'image-type-available-p :and-return-value t)
    (spy-on 'svg-image :and-return-value '(image :type svg)))

  (it "shows the assignee's initials after the key, outside the heading text"
    (with-temp-buffer
      (go-jira--insert-issue '(:key "SAC-1" :summary "Fix it" :assignee "Ag Ibragimov"))
      (goto-char (point-min))
      (expect (buffer-substring-no-properties (point) (line-end-position))
              :to-equal "** SAC-1: Fix it")
      (let ((ov (car (overlays-in (point-min) (point-max)))))
        (expect (substring-no-properties (overlay-get ov 'after-string))
                :to-equal "AI ")
        (expect (overlay-end ov) :to-equal (+ (point) (length "** SAC-1: "))))))

  (it "shows no badge for an unassigned issue"
    (with-temp-buffer
      (go-jira--insert-issue '(:key "SAC-2" :summary "Nobody's" :assignee nil))
      (expect (overlays-in (point-min) (point-max)) :to-be nil)
      (expect (buffer-string) :to-match ":ASSIGNEE: Unassigned"))))

(describe "go-jira--group-issues-by-column"
  (it "groups issues by column based on status IDs"
    (let ((issues (list
                   (list :key "SAC-1" :status-id "1" :summary "Issue 1")
                   (list :key "SAC-2" :status-id "10000" :summary "Issue 2")
                   (list :key "SAC-3" :status-id "10001" :summary "Issue 3")
                   (list :key "SAC-4" :status-id "1" :summary "Issue 4")))
          (columns '(("To Do" "1" "10000")
                     ("Done" "10001"))))
      (let ((grouped (go-jira--group-issues-by-column issues columns)))
        (expect (length grouped) :to-equal 2)
        
        ;; Check "To Do" column
        (let ((todo-group (assoc "To Do" grouped)))
          (expect (length (cdr todo-group)) :to-equal 3)
          (expect (plist-get (nth 0 (cdr todo-group)) :key) :to-equal "SAC-1")
          (expect (plist-get (nth 1 (cdr todo-group)) :key) :to-equal "SAC-2")
          (expect (plist-get (nth 2 (cdr todo-group)) :key) :to-equal "SAC-4"))
        
        ;; Check "Done" column
        (let ((done-group (assoc "Done" grouped)))
          (expect (length (cdr done-group)) :to-equal 1)
          (expect (plist-get (car (cdr done-group)) :key) :to-equal "SAC-3")))))
  
  (it "handles empty columns"
    (let ((issues (list
                   (list :key "SAC-1" :status-id "1" :summary "Issue 1")))
          (columns '(("To Do" "1")
                     ("Done" "10001"))))
      (let ((grouped (go-jira--group-issues-by-column issues columns)))
        (expect (length grouped) :to-equal 2)
        
        ;; Check "To Do" has issues
        (let ((todo-group (assoc "To Do" grouped)))
          (expect (length (cdr todo-group)) :to-equal 1))
        
        ;; Check "Done" is empty
        (let ((done-group (assoc "Done" grouped)))
          (expect (cdr done-group) :to-equal nil))))))

(describe "go-jira--fetch-active-sprints"
  :var (original-find-exe original-shell-command)
  
  (before-each
    (setq original-find-exe (symbol-function 'go-jira--find-exe))
    (setq original-shell-command (symbol-function 'shell-command-to-string)))
  
  (after-each
    (fset 'go-jira--find-exe original-find-exe)
    (fset 'shell-command-to-string original-shell-command))
  
  (it "returns list of active sprint IDs"
    (fset 'go-jira--find-exe (lambda () "jira"))
    (fset 'shell-command-to-string
          (lambda (cmd)
            "{\"values\": [{\"id\": 16727, \"name\": \"Sprint 1\", \"state\": \"active\"}, {\"id\": 16963, \"name\": \"Sprint 2\", \"state\": \"active\"}]}"))
    
    (let ((result (go-jira--fetch-active-sprints 3018)))
      (expect result :to-equal '(16727 16963))))
  
  (it "returns nil when no active sprints"
    (fset 'go-jira--find-exe (lambda () "jira"))
    (fset 'shell-command-to-string
          (lambda (cmd)
            "{\"values\": []}"))
    
    (let ((result (go-jira--fetch-active-sprints 3018)))
      (expect result :to-equal nil)))
  
  (it "returns single sprint ID in a list"
    (fset 'go-jira--find-exe (lambda () "jira"))
    (fset 'shell-command-to-string
          (lambda (cmd)
            "{\"values\": [{\"id\": 16727, \"name\": \"Sprint 1\", \"state\": \"active\"}]}"))
    
    (let ((result (go-jira--fetch-active-sprints 3018)))
      (expect result :to-equal '(16727)))))

(describe "go-jira--adjust-heading-levels"
  (it "adjusts org heading levels relative to base level"
    (let ((text "* Heading 1\nSome text\n** Subheading\nMore text\n* Heading 2\n")
          (base-level 2))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "*** Heading 1\nSome text\n**** Subheading\nMore text\n*** Heading 2\n")))
  
  (it "handles single-level headings"
    (let ((text "* Only one level\n")
          (base-level 3))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "**** Only one level\n")))
  
  (it "doesn't modify text without headings"
    (let ((text "Just plain text\nNo headings here\n")
          (base-level 2))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "Just plain text\nNo headings here\n")))
  
  (it "doesn't modify asterisks not followed by space"
    (let ((text "* Heading\n*bold text*\n** Subheading\n")
          (base-level 1))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "** Heading\n*bold text*\n*** Subheading\n")))

  (it "doesn't modify escaped asterisks inside example blocks"
    (let ((text "#+begin_example\n,* could use incrementalLoadError state\n,* another line\n#+end_example\n")
          (base-level 2))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "#+begin_example\n,* could use incrementalLoadError state\n,* another line\n#+end_example\n")))

  (it "doesn't modify content inside src blocks"
    (let ((text "#+begin_src python\n,* item1\nprint('hello')\n#+end_src\n")
          (base-level 2))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "#+begin_src python\n,* item1\nprint('hello')\n#+end_src\n")))

  (it "adjusts headings but preserves example block content"
    (let ((text "* Real Heading\n#+begin_example\n,* not a heading\n#+end_example\n** Another Heading\n")
          (base-level 2))
      (expect (go-jira--adjust-heading-levels text base-level)
              :to-equal "*** Real Heading\n#+begin_example\n,* not a heading\n#+end_example\n**** Another Heading\n"))))

(describe "Board data integration"
  (it "board data contains all required fields"
    (let ((board-data (list :id 3018
                            :name "Test Board"
                            :type "scrum"
                            :project "SAC"
                            :filter-id 12345
                            :jql "project = SAC"
                            :columns '(("To Do" "1") ("Done" "2"))
                            :active-sprint-ids '(16727 16963))))
      (expect (plist-get board-data :id) :to-equal 3018)
      (expect (plist-get board-data :name) :to-equal "Test Board")
      (expect (plist-get board-data :active-sprint-ids) :to-equal '(16727 16963))
      (expect (length (plist-get board-data :columns)) :to-equal 2))))

(describe "go-jira-board-view-issue"
  (before-each
    (spy-on 'go-jira-view-ticket))

  (it "views the ticket from inside one of its comments"
    (with-temp-buffer
      (insert "* To Do\n"
              "** SAC-4242: A ticket\n:PROPERTIES:\n:ISSUE_KEY: SAC-4242\n:END:\n"
              "*** Comments\n"
              "**** Jane Roe - 2026-10-19 Mon 10:00\n"
              ":PROPERTIES:\n:JIRA_COMMENT_ID: 1\n:END:\n"
              "A comment body.\n")
      (org-mode)
      (search-backward "A comment body")
      (go-jira-board-view-issue)
      (expect 'go-jira-view-ticket :to-have-been-called-with "SAC-4242")))

  (it "does nothing on a column heading"
    (with-temp-buffer
      (insert "* To Do\n")
      (org-mode)
      (goto-char (point-min))
      (go-jira-board-view-issue)
      (expect 'go-jira-view-ticket :not :to-have-been-called))))

;;; Tests: URL functions for board view

(defconst go-jira-board-test--buffer-content
  "#+COLUMNS: %50ITEM %12TODO %15ASSIGNEE %12PRIORITY %10ISSUETYPE %25LABELS
#+TITLE: Test Board

* To Do
** SAC-123: Test Issue Title
:PROPERTIES:
:ISSUE_KEY: SAC-123
:TODO: Open
:ASSIGNEE: John Doe
:PRIORITY: High
:ISSUETYPE: Bug
:END:
** SAC-456: Another Issue
:PROPERTIES:
:ISSUE_KEY: SAC-456
:TODO: Open
:ASSIGNEE: Jane Smith
:PRIORITY: Medium
:ISSUETYPE: Story
:END:
* Done
** SAC-789: Done Issue
:PROPERTIES:
:ISSUE_KEY: SAC-789
:TODO: Done
:ASSIGNEE: John Doe
:PRIORITY: Low
:ISSUETYPE: Task
:END:
"
  "Mock board view buffer content for URL tests.")

(defun go-jira-board-test--setup-board-buffer ()
  "Create a board-view buffer with mock content and board data."
  (let ((buf (generate-new-buffer "*test-jira-board-url*")))
    (with-current-buffer buf
      (insert go-jira-board-test--buffer-content)
      (org-mode)
      (setq major-mode 'go-jira-board-view-mode)
      (setq-local go-jira--board-data
                  (list :id 3018
                        :name "Test Board"
                        :type "scrum"
                        :project "SAC"
                        :filter-id 12345
                        :jql "project = SAC"
                        :columns '(("To Do" "1") ("Done" "2"))
                        :active-sprint-ids '(16727)))
      (goto-char (point-min))
      buf)))

(describe "go-jira-board-view-mode-map"
  (it "opens and copies what point is on with C-c C-o and C-c C-y"
    (expect (lookup-key go-jira-board-view-mode-map (kbd "C-c C-o"))
            :to-be 'go-jira-open-at-point)
    (expect (lookup-key go-jira-board-view-mode-map (kbd "C-c C-y"))
            :to-be 'go-jira-copy-url-at-point))

  (it "binds nothing of its own on C-c M-o and C-c M-y"
    ;; The mode sets the Org parent only when it first runs, so look at the
    ;; map's own bindings rather than at whatever a parent adds.
    (let ((own (copy-keymap go-jira-board-view-mode-map)))
      (set-keymap-parent own nil)
      (dolist (key '("C-c M-o" "C-c M-y"))
        (expect (lookup-key own (kbd key)) :to-be nil))))

  (it "drafts comments and replies on C-c M-c and leaves C-c C-r to Org"
    (expect (lookup-key go-jira-board-view-mode-map (kbd "C-c M-c")) :to-be 'go-jira-comment-add)
    (let ((own (copy-keymap go-jira-board-view-mode-map)))
      (set-keymap-parent own nil)
      (expect (lookup-key own (kbd "C-c C-r")) :to-be nil))))

(describe "go-jira-copy-url-at-point in a board"
  (before-each
    (spy-on 'go-jira-ticket->url
            :and-call-fake (lambda (key) (format "https://example.com/%s" key))))

  (it "copies the board URL from a column heading"
    (with-current-buffer (go-jira-board-test--setup-board-buffer)
      (re-search-forward "^\\* To Do")
      (go-jira-copy-url-at-point)
      (expect (car kill-ring)
              :to-equal "https://example.atlassian.net/secure/RapidBoard.jspa?rapidView=3018")
      (kill-buffer)))

  (it "copies the ticket URL from a ticket's drawer"
    (with-current-buffer (go-jira-board-test--setup-board-buffer)
      (re-search-forward "^:ASSIGNEE: Jane Smith")
      (go-jira-copy-url-at-point)
      (expect (car kill-ring) :to-equal "https://example.com/SAC-456")
      (kill-buffer))))

(describe "go-jira-board-view--board-url"
  (it "constructs the correct board URL"
    (with-current-buffer (go-jira-board-test--setup-board-buffer)
      (expect (go-jira-board-view--board-url)
              :to-equal "https://example.atlassian.net/secure/RapidBoard.jspa?rapidView=3018")
      (kill-buffer)))

  (it "signals error when no board data in buffer"
    (with-temp-buffer
      (org-mode)
      (setq major-mode 'go-jira-board-view-mode)
      (expect (go-jira-board-view--board-url)
              :to-throw 'user-error))))

(describe "go-jira-board-refresh"
  (it "calls go-jira-display-board with force-refresh"
    (with-current-buffer (go-jira-board-test--setup-board-buffer)
      (let (captured-args)
        (cl-letf (((symbol-function 'go-jira-display-board)
                   (lambda (&optional board-data force-refresh)
                     (setq captured-args (list board-data force-refresh)))))
          (go-jira-board-refresh)
          (expect (car captured-args) :to-equal go-jira--board-data)
          (expect (cadr captured-args) :to-be-truthy)))
      (kill-buffer)))

  (it "signals error when no board data"
    (with-temp-buffer
      (expect (go-jira-board-refresh)
              :to-throw 'user-error))))

(describe "Editing a ticket in a board"
  (it "sends only the title when only the title changed"
    ;; A description sent back unchanged would still go through pandoc.
    (let* ((sent nil)
           (encode (symbol-function 'json-encode))
           (buf (go-jira--build-board-buffer
                 '(:id 1 :name "Edit" :columns (("Open" "1")))
                 (list '(:key "SAC-1" :summary "Old title" :status-id "1" :status-name "Open")))))
      (unwind-protect
          (cl-letf (((symbol-function 'json-encode) (lambda (obj) (setq sent obj) (funcall encode obj)))
                    ((symbol-function 'call-process) (lambda (&rest _) 0))
                    ((symbol-function 'go-jira--download-attachments-async) #'ignore))
            (go-jira--insert-issue-content "SAC-1" '(:description "Keep *this* description.")
                                           nil nil buf)
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "^\\*\\* SAC-1: ")
              (go-jira-edit)
              (let ((inhibit-read-only t))
                (re-search-forward "Old title")
                (replace-match "New title"))
              (go-jira-edit-submit))
            (expect sent :to-equal '(:fields (:summary "New title"))))
        (kill-buffer buf))))

  (it "sends an edited description, converted, with its headings back at Jira's levels"
    (let* ((sent nil)
           (encode (symbol-function 'json-encode))
           (buf (go-jira--build-board-buffer
                 '(:id 1 :name "Edit" :columns (("Open" "1")))
                 (list '(:key "SAC-1" :summary "Title" :status-id "1" :status-name "Open")))))
      (unwind-protect
          (cl-letf (((symbol-function 'json-encode) (lambda (obj) (setq sent obj) (funcall encode obj)))
                    ((symbol-function 'call-process) (lambda (&rest _) 0))
                    ((symbol-function 'go-jira--download-attachments-async) #'ignore))
            (go-jira--insert-issue-content
             "SAC-1" '(:description "Some *bold* text.\n\nh1. Steps\n\nRun it.")
             "SAC-2: A subtask" nil buf)
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "^:END:\n")
              ;; No Description heading; the description's own headings sit
              ;; below the sections, so Subtasks is where it ends.
              (expect (buffer-substring-no-properties (point) (point-max))
                      :to-equal "\nSome *bold* text.\n\n**** Steps\nRun it.\n*** Subtasks\nSAC-2: A subtask\n\n")
              (re-search-backward "^\\*\\* SAC-1: ")
              (go-jira-edit)
              (let ((inhibit-read-only t))
                (re-search-forward "Run it")
                (replace-match "Run it twice"))
              (go-jira-edit-submit))
            (expect sent :to-equal '(:fields (:description "Some *bold* text.\n\nh1. Steps\nRun it twice."))))
        (kill-buffer buf))))

  (it "shows a mentioned user by name, and an edited comment sends the mention back"
    (let* ((sent nil)
           (names (make-hash-table :test 'equal))
           (comment (go-jira-test-specs-parse
                     "{\"id\": \"10\", \"body\": \"[~accountid:b2] ok\", \"author\": {\"displayName\": \"Ann\"}}"))
           (buf (go-jira--build-board-buffer
                 '(:id 1 :name "Edit" :columns (("Open" "1")))
                 (list '(:key "SAC-1" :summary "Title" :status-id "1" :status-name "Open")))))
      (puthash "accountid:b2" "Bob Roe" names)
      (unwind-protect
          (cl-letf (((symbol-function 'go-jira-comment-put)
                     (lambda (_key id body) (push (cons id body) sent) t))
                    ((symbol-function 'call-process) (lambda (&rest _) 0))
                    ((symbol-function 'go-jira--download-attachments-async) #'ignore))
            (go-jira--insert-issue-content
             "SAC-1" (list :comments (list comment) :parent-map (make-hash-table :test 'equal)
                           :user-names names)
             nil nil buf)
            (with-current-buffer buf
              (goto-char (point-min))
              (re-search-forward "^\\*\\* SAC-1: ")
              ;; In a board the edit session narrows to the ticket and moves point.
              (go-jira-edit)
              (re-search-forward (regexp-quote "[[jira-user:accountid:b2][@Bob Roe]] ok"))
              (let ((inhibit-read-only t))
                (insert ", thanks"))
              (go-jira-edit-submit))
            (expect sent :to-equal '(("10" . "[~accountid:b2] ok, thanks"))))
        (kill-buffer buf)))))

(describe "go-jira--fetch-issue-details"
  (before-each
    (clrhash go-jira-mention--names))

  (it "gives the description, the comments and the names of the users the issue mentions"
    (spy-on 'shell-command-to-string
            :and-return-value "{\"key\": \"SAC-1\", \"fields\": {
                                 \"description\": \"[~accountid:a1] and [~accountid:b2]\",
                                 \"reporter\": {\"accountId\": \"a1\", \"displayName\": \"Ann\"},
                                 \"comment\": {\"comments\": [{\"id\": \"10\", \"body\": \"ok\"}]}}}")
    (spy-on 'go-jira-comment--request
            :and-return-value (go-jira-test-specs-parse
                               "{\"values\": [{\"accountId\": \"b2\", \"displayName\": \"Bob\"}]}"))
    ;; Defined in go-jira.el, which this suite fakes.
    (spy-on 'go-jira--parse-attachments)
    (spy-on 'go-jira--fetch-comment-parent-ids :and-return-value (make-hash-table :test 'equal))
    (let* ((details (go-jira--fetch-issue-details "SAC-1"))
           (names (plist-get details :user-names)))
      (expect 'shell-command-to-string :to-have-been-called-with "jira view SAC-1 --template json")
      (expect (plist-get details :description) :to-equal "[~accountid:a1] and [~accountid:b2]")
      (expect (mapcar (lambda (c) (gethash 'id c)) (plist-get details :comments)) :to-equal '("10"))
      (expect (hash-table-p (plist-get details :parent-map)) :to-be t)
      (expect 'go-jira--fetch-comment-parent-ids :to-have-been-called-with "SAC-1")
      (expect (gethash "accountid:a1" names) :to-equal "Ann")
      (expect (gethash "accountid:b2" names) :to-equal "Bob")))

  (it "warns and gives nil when the answer is no JSON"
    (spy-on 'shell-command-to-string :and-return-value "jira: not found")
    ;; The real message returns its text, so a handler that drops its nil shows.
    (spy-on 'message :and-call-through)
    (expect (go-jira--fetch-issue-details "SAC-1") :to-be nil)
    (expect 'message :to-have-been-called)))

(describe "go-jira--insert-issue-content"
  (it "inserts a comment without markup as it is, without pandoc"
    ;; pandoc would collapse the two spaces.
    (let ((buf (go-jira--build-board-buffer
                '(:id 1 :name "Plain" :columns (("Open" "1")))
                (list '(:key "SAC-1" :summary "Title" :status-id "1" :status-name "Open")))))
      (unwind-protect
          (cl-letf (((symbol-function 'go-jira--download-attachments-async) #'ignore))
            (go-jira--insert-issue-content
             "SAC-1" (list :comments (list (go-jira-test-specs-parse "{\"id\": \"10\", \"body\": \"ok  done\"}"))
                           :parent-map (make-hash-table :test 'equal))
             nil nil buf)
            (expect (with-current-buffer buf (buffer-string)) :to-match "^ok  done$"))
        (kill-buffer buf)))))

(describe "Expanding a board issue again"
  :var (buf)
  (before-each
    (setq buf (go-jira--build-board-buffer
               '(:id 1 :name "Again" :columns (("Open" "1")))
               (list '(:key "SAC-1" :summary "First" :status-id "1" :status-name "Open")
                     '(:key "SAC-2" :summary "Second" :status-id "1" :status-name "Open"))))
    (spy-on 'go-jira--download-attachments-async))

  (after-each
    (kill-buffer buf))

  (it "replaces what the earlier fetch inserted, and leaves the next issue alone"
    (go-jira--insert-issue-content "SAC-1" '(:description "Old text.") "SAC-3: A subtask" nil buf)
    (let ((old (with-current-buffer buf (buffer-string))))
      (go-jira--insert-issue-content "SAC-1" '(:description "New text.") "SAC-3: A subtask" nil buf)
      (expect (with-current-buffer buf (buffer-string))
              :to-equal (string-replace "Old text." "New text." old))))

  (it "fetches nothing while an edit session runs, since the fetch would replace the edits"
    (spy-on 'go-jira--fetch-and-insert-issue-content-async)
    (spy-on 'message)
    (with-current-buffer buf
      (goto-char (point-min))
      (re-search-forward "^\\*\\* SAC-1: ")
      (setq-local go-jira-edit--active-overlay (make-overlay 1 1))
      (go-jira--on-cycle-expand-issue 'subtree)
      (expect 'go-jira--fetch-and-insert-issue-content-async :not :to-have-been-called)
      (setq-local go-jira-edit--active-overlay nil)
      (go-jira--on-cycle-expand-issue 'subtree)
      (expect 'go-jira--fetch-and-insert-issue-content-async :to-have-been-called))))

(provide 'go-jira-board-tests)
;;; go-jira-board-tests.el ends here
