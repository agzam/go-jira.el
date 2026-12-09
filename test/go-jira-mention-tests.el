;;; go-jira-mention-tests.el --- Tests for go-jira-mention -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Keywords: tools jira
;; Homepage: https://github.com/agzam/go-jira.el
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for the display names of mentioned users and the jira-user link.
;;
;;; Code:

(require 'buttercup)
(require 'org)
(require 'test-check)
(require 'go-jira-test-specs)

(load-file "go-jira-mention.el")

(defun go-jira-mention-tests--fake-jira (output &optional status)
  "Return a script that prints OUTPUT and exits with STATUS, like jira.
It writes its arguments to the file named after it plus \".args\"."
  (let ((script (make-temp-file "go-jira-fake-jira-")))
    (with-temp-file script
      (insert "#!/bin/sh\nprintf '%s\\n' \"$@\" > \"$0.args\"\ncat <<'EOF'\n" output "\nEOF\n"
              (format "exit %d\n" (or status 0))))
    (set-file-modes script #o755)
    script))

(defun go-jira-mention-tests--expect-failed-fetch (output status)
  "Expect a fetch whose jira prints OUTPUT and exits with STATUS to fail."
  (let* ((go-jira-mention--names (make-hash-table :test 'equal))
         (script (go-jira-mention-tests--fake-jira output status)))
    (spy-on 'go-jira--find-exe :and-return-value script)
    (spy-on 'message)
    (unwind-protect
        (progn
          (go-jira-mention--wait (go-jira-mention--fetch-users "SAC-2"))
          (expect (gethash "SAC-2" go-jira-mention--user-fetches) :to-be nil)
          (expect 'message :to-have-been-called-with "go-jira: could not fetch the users of %s" "SAC-2")
          (expect (hash-table-count go-jira-mention--names) :to-equal 0))
      (delete-file script)
      (delete-file (concat script ".args")))))

(defun go-jira-mention-tests--ticket-buffer (text)
  "Return an Org buffer of ticket SAC-1 with a comment draft holding TEXT.
Point is at the end of TEXT, two headings below the one with the key."
  (let ((buffer (generate-new-buffer " *go-jira-mention-test*")))
    (with-current-buffer buffer
      (org-mode)
      (insert "* SAC-1: T\n:PROPERTIES:\n:ISSUE_KEY: SAC-1\n:END:\n** Comments\n*** New comment\n" text))
    buffer))

(defun go-jira-mention-tests--name-at (before &optional after)
  "Return the name `go-jira-mention--name-start' sees with BEFORE before point.
AFTER follows point.  Nil when it sees no name."
  (with-temp-buffer
    (org-mode)
    (insert before)
    (save-excursion (insert (or after "")))
    (when-let* ((start (go-jira-mention--name-start)))
      (buffer-substring-no-properties start (point)))))

(defun go-jira-mention-tests--names (json)
  "Return the names `go-jira-mention-names' gives for the issue in JSON."
  (go-jira-mention-names (go-jira-test-specs-parse json)))

(describe "go-jira-mention-names"
  (before-each
    (clrhash go-jira-mention--names))

  (it "names the users the issue holds without a request"
    (spy-on 'go-jira-comment--request)
    (let ((names (go-jira-mention-tests--names
                  "{\"fields\": {\"reporter\": {\"accountId\": \"712020:a1\", \"displayName\": \"Ann Lee\"},
                                 \"description\": \"cc [~accountid:712020:a1]\",
                                 \"comment\": {\"comments\": [
                                   {\"author\": {\"accountId\": \"b2\", \"displayName\": \"Bob\"},
                                    \"body\": \"thanks [~accountid:b2]\"}]}}}")))
      (expect (gethash "accountid:712020:a1" names) :to-equal "Ann Lee")
      (expect (gethash "accountid:b2" names) :to-equal "Bob")
      (expect 'go-jira-comment--request :not :to-have-been-called)))

  (it "asks for the users it does not know in one request, each once"
    (spy-on 'go-jira-comment--request
            :and-return-value (go-jira-test-specs-parse
                               "{\"values\": [{\"accountId\": \"712020:c3\", \"displayName\": \"Cy Doe\"},
                                             {\"accountId\": \"d4\", \"displayName\": \"Di\"}]}"))
    (let ((names (go-jira-mention-tests--names
                  "{\"fields\": {\"description\": \"[~accountid:712020:c3] and [~accountid:d4]\",
                                 \"comment\": {\"comments\": [{\"body\": \"again [~accountid:712020:c3]\"}]}}}")))
      (expect (gethash "accountid:712020:c3" names) :to-equal "Cy Doe")
      (expect (gethash "accountid:d4" names) :to-equal "Di")
      (expect (spy-calls-all-args 'go-jira-comment--request)
              :to-equal '(("GET" "rest/api/2/user/bulk?accountId=712020%3Ac3&accountId=d4&maxResults=2")))))

  (it "asks nothing more about a user it looked up before"
    (spy-on 'go-jira-comment--request
            :and-return-value (go-jira-test-specs-parse
                               "{\"values\": [{\"accountId\": \"c3\", \"displayName\": \"Cy\"}]}"))
    (go-jira-mention-tests--names "{\"fields\": {\"description\": \"[~accountid:c3]\"}}")
    (go-jira-mention-tests--names "{\"fields\": {\"description\": \"again [~accountid:c3]\"}}")
    (expect 'go-jira-comment--request :to-have-been-called-times 1))

  (it "leaves a user unnamed and signals nothing when the request fails"
    (spy-on 'go-jira-comment--request :and-throw-error 'error)
    (expect (gethash "accountid:e5"
                     (go-jira-mention-tests--names "{\"fields\": {\"description\": \"[~accountid:e5]\"}}"))
            :to-be nil))

  (it "names a Data Center user from the issue and never asks Jira about one"
    (spy-on 'go-jira-comment--request)
    (let ((names (go-jira-mention-tests--names
                  "{\"fields\": {\"assignee\": {\"name\": \"jsmith\", \"displayName\": \"John Smith\"},
                                 \"description\": \"[~jsmith] and [~kdoe]\"}}")))
      (expect (gethash "jsmith" names) :to-equal "John Smith")
      (expect (gethash "kdoe" names) :to-be nil)
      (expect 'go-jira-comment--request :not :to-have-been-called)))

  (it "reads a response that is no issue"
    (spy-on 'go-jira-comment--request)
    (expect (hash-table-p (go-jira-mention-tests--names "{\"errorMessages\": [\"No issue\"]}")) :to-be t)
    (expect 'go-jira-comment--request :not :to-have-been-called)))

(describe "go-jira-mention-url"
  (before-each
    (spy-on 'go-jira--base-url :and-return-value "https://x.atlassian.net"))

  (it "gives the profile of a Cloud account"
    (expect (go-jira-mention-url "accountid:712020:c3")
            :to-equal "https://x.atlassian.net/secure/ViewProfile.jspa?accountId=712020%3Ac3"))

  (it "gives the profile of a Data Center user name"
    (expect (go-jira-mention-url "j.smith")
            :to-equal "https://x.atlassian.net/secure/ViewProfile.jspa?name=j.smith")))

(describe "A jira-user link"
  (it "opens the user's profile when followed"
    (spy-on 'go-jira--base-url :and-return-value "https://x.atlassian.net")
    (spy-on 'browse-url)
    (with-temp-buffer
      (org-mode)
      (insert "see [[jira-user:accountid:c3][@Cy Doe]] now")
      (goto-char (point-min))
      (search-forward "@Cy")
      (org-open-at-point)
      (expect 'browse-url :to-have-been-called-with
              "https://x.atlassian.net/secure/ViewProfile.jspa?accountId=c3"))))

(describe "go-jira-mention--candidates"
  (it "labels each user by name, sorted, and adds the target where a name is shared"
    (let ((go-jira-mention--names (make-hash-table :test 'equal)))
      (puthash "accountid:b2" "Bob" go-jira-mention--names)
      (puthash "accountid:a1" "Ann Lee" go-jira-mention--names)
      (puthash "accountid:a2" "Ann Lee" go-jira-mention--names)
      (expect (sort (go-jira-mention--candidates) (lambda (a b) (string< (car a) (car b))))
              :to-equal '(("Ann Lee (accountid:a1)" "accountid:a1" "Ann Lee")
                          ("Ann Lee (accountid:a2)" "accountid:a2" "Ann Lee")
                          ("Bob" "accountid:b2" "Bob")))))

  (it "labels each user once, and a label leads back to its user"
    (tc/checking "candidate labels" 100
                 [pairs (gen/vector (gen/tuple (gen/fmap (lambda (n) (format "accountid:%d" n)) (gen/choose 1 30))
                                               (gen/elements '("Ann Lee" "ann lee" "Ann Lee Jr" "Bob" "Zoë")))
                                    0 12)]
      (let ((go-jira-mention--names (make-hash-table :test 'equal)))
        (seq-do (lambda (pair) (puthash (aref pair 0) (aref pair 1) go-jira-mention--names)) pairs)
        (let ((candidates (go-jira-mention--candidates)))
          (expect (length candidates) :to-equal (hash-table-count go-jira-mention--names))
          (expect (mapcar #'caddr candidates) :to-equal (sort (mapcar #'caddr candidates) #'string<))
          (dolist (candidate candidates)
            (pcase-let ((`(,label ,target ,name) candidate))
              (expect (gethash target go-jira-mention--names) :to-equal name)
              (expect label :to-equal (if (= 1 (seq-count (lambda (c) (equal (caddr c) name)) candidates))
                                          name
                                        (format "%s (%s)" name target))))))))))

(describe "go-jira-markup-mention-link"
  (it "goes back to Jira as the mention of its target, whatever name it shows"
    (tc/checking "mention link" 30
                 [target (gen/one-of (list (gen/fmap (lambda (n) (format "accountid:712020:%x" n)) gen/nat)
                                           (gen/elements '("jsmith" "j.smith" "j_smith"))))
                  name (gen/fmap (lambda (s) (string-replace "\n" " " s)) gen/string-ascii)]
      (let ((link (go-jira-markup-mention-link target name)))
        (expect (go-jira-markup-from-org (concat "cc " link " now")) :to-equal (format "cc [~%s] now" target))
        (expect (with-temp-buffer
                  (org-mode)
                  (insert link)
                  (goto-char 3)
                  (org-element-property :path (org-element-context)))
                :to-equal target)))))

(describe "go-jira-mention--fetch-users"
  (before-each
    (clrhash go-jira-mention--user-fetches))

  (it "records the users assignable to the issue, once a session"
    (let* ((go-jira-mention--names (make-hash-table :test 'equal))
           (script (go-jira-mention-tests--fake-jira
                    "[{\"accountId\": \"712020:c3\", \"displayName\": \"Cy Doe\"}]")))
      (spy-on 'go-jira--find-exe :and-return-value script)
      (unwind-protect
          (let ((process (go-jira-mention--fetch-users "SAC-1")))
            (go-jira-mention--wait process)
            (expect (gethash "accountid:712020:c3" go-jira-mention--names) :to-equal "Cy Doe")
            (expect (with-temp-buffer (insert-file-contents (concat script ".args")) (buffer-string))
                    :to-equal "request\nrest/api/2/user/assignable/search?issueKey=SAC-1&maxResults=1000\n--method\nGET\n")
            (expect (go-jira-mention--fetch-users "SAC-1") :to-be process)
            (expect 'go-jira--find-exe :to-have-been-called-times 1)
            ;; Emacs may exit during a fetch without asking, and the output goes.
            (expect (process-query-on-exit-flag process) :to-be nil)
            (expect (buffer-live-p (process-buffer process)) :to-be nil))
        (delete-file script)
        (delete-file (concat script ".args")))))

  (it "forgets the issue and says so when jira fails, so the next call tries again"
    (go-jira-mention-tests--expect-failed-fetch "jira: 401 Unauthorized" 1))

  (it "forgets the issue when Jira answers with an error instead of users"
    (go-jira-mention-tests--expect-failed-fetch "{\"errorMessages\": [\"No issue\"]}" 0))

  (it "starts nothing without a jira executable"
    (spy-on 'go-jira--find-exe :and-throw-error 'error)
    (expect (go-jira-mention--fetch-users "SAC-3") :to-be nil)))

(describe "go-jira-insert-mention"
  (before-each
    (spy-on 'go-jira-mention--fetch-users))

  (it "inserts the mention of the picked user at point, after the ticket's users arrive"
    (let ((go-jira-mention--names (make-hash-table :test 'equal))
          (buffer (go-jira-mention-tests--ticket-buffer "cc ")))
      (puthash "accountid:c3" "Collin Simon" go-jira-mention--names)
      (spy-on 'go-jira-mention--fetch-users :and-return-value 'the-fetch)
      (spy-on 'go-jira-mention--wait)
      (spy-on 'completing-read :and-return-value "Collin Simon")
      (unwind-protect
          (with-current-buffer buffer
            (go-jira-insert-mention)
            (expect (buffer-substring (line-beginning-position) (point))
                    :to-equal "cc [[jira-user:accountid:c3][@Collin Simon]]")
            (expect 'go-jira-mention--fetch-users :to-have-been-called-with "SAC-1")
            (expect 'go-jira-mention--wait :to-have-been-called-with 'the-fetch)
            (pcase-let ((`(,prompt ,_table ,predicate ,require-match) (spy-calls-args-for 'completing-read 0)))
              (expect prompt :to-equal "Mention: ")
              (expect predicate :to-be nil)
              (expect require-match :to-be t)))
        (kill-buffer buffer))))

  (it "inserts nothing when the input names nobody"
    (let ((go-jira-mention--names (make-hash-table :test 'equal))
          (buffer (go-jira-mention-tests--ticket-buffer "cc ")))
      (puthash "accountid:c3" "Collin Simon" go-jira-mention--names)
      (spy-on 'completing-read :and-return-value "")
      (unwind-protect
          (with-current-buffer buffer
            (go-jira-insert-mention)
            (expect (buffer-substring (line-beginning-position) (point)) :to-equal "cc "))
        (kill-buffer buffer))))

  (it "says so when it knows no user, and refuses a read-only buffer"
    (let ((go-jira-mention--names (make-hash-table :test 'equal))
          (buffer (go-jira-mention-tests--ticket-buffer "cc ")))
      (unwind-protect
          (with-current-buffer buffer
            (expect (go-jira-insert-mention) :to-throw 'user-error)
            (setq buffer-read-only t)
            (expect (go-jira-insert-mention) :to-throw 'buffer-read-only))
        (kill-buffer buffer)))))

(defconst go-jira-mention-tests--name
  (gen/fmap (lambda (chars) (apply #'string chars))
            (gen/list (gen/elements (string-to-list "acZ09._'-éø"))))
  "Generator of what a user types after an @, possibly nothing.")

(defconst go-jira-mention-tests--prefix
  (gen/elements '("" "Thanks" "cc the" "x"))
  "Generator of plain text before the character that precedes an @.")

(describe "go-jira-mention--name-start"
  (it "sees the typed name after an @ at a line start, after whitespace or after ("
    (tc/checking "@ starts a name" 100 [prefix go-jira-mention-tests--prefix
                                        lead (gen/elements '(nil " " "\t" "("))
                                        name go-jira-mention-tests--name]
      (expect (go-jira-mention-tests--name-at (concat (if lead (concat prefix lead) "") "@" name))
              :to-equal name)))

  (it "sees no name after an @ that follows any other character"
    (tc/checking "@ inside a word" 100 [prefix go-jira-mention-tests--prefix
                                        before (gen/elements (string-to-list "aZ9é._-'=[:@"))
                                        name go-jira-mention-tests--name]
      (expect (go-jira-mention-tests--name-at (concat prefix (string before) "@" name))
              :to-be nil)))

  (it "sees the name after an @ that starts a word"
    (expect (go-jira-mention-tests--name-at "Thanks @col") :to-equal "col")
    (expect (go-jira-mention-tests--name-at "@col") :to-equal "col")
    (expect (go-jira-mention-tests--name-at "cc (@o'bri") :to-equal "o'bri")
    (expect (go-jira-mention-tests--name-at "Thanks @") :to-equal ""))

  (it "sees no name in an email address, in code or in a link"
    (expect (go-jira-mention-tests--name-at "mail ann@col") :to-be nil)
    (expect (go-jira-mention-tests--name-at "#+begin_src java\n@Overr" "\n#+end_src") :to-be nil)
    (expect (go-jira-mention-tests--name-at "#+begin_example\n@col" "\n#+end_example") :to-be nil)
    (expect (go-jira-mention-tests--name-at "run =a @col" "=") :to-be nil)
    (expect (go-jira-mention-tests--name-at "[[https://example.com][see @col" "]]") :to-be nil)))

(describe "go-jira-mention-completion-at-point"
  :var (buffer)
  (before-each
    (setq buffer (go-jira-mention-tests--ticket-buffer "Thanks @coll"))
    (spy-on 'go-jira-mention--fetch-users))

  (after-each
    (kill-buffer buffer))

  (it "turns the @ and a completed name into a mention, and starts the ticket's fetch"
    (let ((go-jira-mention--names (make-hash-table :test 'equal))
          (completion-styles '(basic))
          (completion-category-overrides nil))
      (puthash "accountid:c3" "Collin Simon" go-jira-mention--names)
      (puthash "accountid:a1" "Ann Lee" go-jira-mention--names)
      (with-current-buffer buffer
        (let ((completion-at-point-functions '(go-jira-mention-completion-at-point)))
          (completion-at-point))
        (expect (buffer-substring (line-beginning-position) (point))
                :to-equal "Thanks [[jira-user:accountid:c3][@Collin Simon]]")
        (expect 'go-jira-mention--fetch-users :to-have-been-called-with "SAC-1"))))

  (it "leaves the text alone when the completion is not final or names nobody"
    (let ((go-jira-mention--names (make-hash-table :test 'equal)))
      (puthash "accountid:c3" "Collin Simon" go-jira-mention--names)
      (with-current-buffer buffer
        (let ((exit (plist-get (nthcdr 3 (go-jira-mention-completion-at-point)) :exit-function)))
          (funcall exit "Collin Simon" 'exact)
          (funcall exit "Nobody" 'finished))
        (expect (buffer-substring (line-beginning-position) (point)) :to-equal "Thanks @coll"))))

  (it "offers no completion where no @ starts a name"
    (with-current-buffer buffer
      (insert " now")
      (expect (go-jira-mention-completion-at-point) :to-be nil)
      (expect 'go-jira-mention--fetch-users :not :to-have-been-called))))

(provide 'go-jira-mention-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; go-jira-mention-tests.el ends here
