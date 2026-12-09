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
(require 'go-jira-test-specs)

(load-file "go-jira-mention.el")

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

(provide 'go-jira-mention-tests)
;;; go-jira-mention-tests.el ends here
