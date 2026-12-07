;;; go-jira-key-tests.el --- Properties of issue key recognition -*- lexical-binding: t; -*-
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
;;  The places that find an issue key at point or in a heading, checked on
;;  generated keys whose project key holds digits and underscores.
;;
;;; Code:

(require 'buttercup)
(require 'org)
(require 'spec)
(require 'test-check)
(require 'go-jira-test-gen)
(require 'go-jira-test-specs)
(require 'go-jira-url)
(require 'go-jira-edit)
(require 'go-jira-eldoc)
(require 'go-jira-embark)

(describe "An issue key"
  (it "is found at point by the key, eldoc and Embark lookups"
    (tc/checking "key at point" 100
                 [key (s/gen :jira/key)
                  before (go-jira-test-gen--phrase 0 3)
                  after (go-jira-test-gen--phrase 0 3)
                  offset gen/nat
                  mode (gen/elements '(text-mode org-mode))]
      (with-temp-buffer
        (funcall mode)
        (insert before " " key ", " after)
        (search-backward key)
        (forward-char (mod offset (length key)))
        (expect (go-jira--key-at-point) :to-equal key)
        (expect (go-jira-eldoc--ticket-at-point) :to-equal key)
        (expect (cadr (go-jira-embark-target-ticket-at-point)) :to-equal key))))

  (it "is read from a board ticket's heading"
    (tc/checking "key in a board heading" 100 [key (s/gen :jira/key)]
      (with-temp-buffer
        (insert "* To Do\n** " key ": Fix it\n")
        (org-mode)
        (setq major-mode 'go-jira-board-view-mode)
        (let ((context (go-jira-edit--get-ticket-context)))
          (expect (plist-get context :key) :to-equal key)
          (expect (go-jira-edit--extract-title context) :to-equal "Fix it")))))

  (it "is no word with one character before the dash, or in lowercase"
    (dolist (word '("F-16" "utf-8" "x86-64" "sac-123"))
      (with-temp-buffer
        (text-mode)
        (insert "an " word " here")
        (search-backward word)
        (forward-char 1)
        (expect (go-jira--key-at-point) :to-be nil)
        (expect (go-jira-eldoc--ticket-at-point) :to-be nil)
        (expect (go-jira-embark-target-ticket-at-point) :to-be nil)))))

(provide 'go-jira-key-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; go-jira-key-tests.el ends here
