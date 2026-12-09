;;; go-jira-test-gen.el --- Generators of Jira markup and Org text -*- lexical-binding: t; no-byte-compile: t; -*-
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
;;  test-check generators for the property specs: documents built from the
;;  pieces of Jira wiki markup and of Org that go-jira-markup converts.
;;
;;; Code:

(require 'test-check)

(defconst go-jira-test-gen--words
  '("alpha" "beta" "build" "fix" "the" "on" "main" "v2" "API" "42" "x" "ok" "Done")
  "Plain words.")

(defconst go-jira-test-gen--tricky
  '("my_var" "MAX_SIZE" "--force" "a--b" "x---y" "wait..." "e.g." "C:\\temp\\new"
    "\\d+" "\\alpha" "50%" "a/b" "(note)" "it's" "\"quoted\"" "#1" "@me" "x^2"
    "~/path" "a*b" "1+1" "C++" "<tag>" "&amp;" "a!" "why?" "key: value" "a;b" "café"
    "$name$" "$5")
  "Words with characters that markup or pandoc may treat specially.")

(defun go-jira-test-gen--word (icon)
  "Return a generator of one word; ICON is how the text writes a literal (x).
Jira escapes it as \\(x), since (x) is an icon there; Org writes it plain."
  (gen/frequency (list (list 6 (gen/elements go-jira-test-gen--words))
                       (list 3 (gen/elements (cons icon go-jira-test-gen--tricky)))
                       (list 1 (gen/not-empty gen/string-alphanumeric)))))

(defun go-jira-test-gen--phrase (min max)
  "Return a generator of MIN to MAX plain words joined by spaces."
  (gen/fmap (lambda (ws) (string-join (append ws nil) " "))
            (gen/vector (gen/elements go-jira-test-gen--words) min max)))

(defun go-jira-test-gen--format (formats)
  "Return a generator of a phrase wrapped in one of FORMATS, format strings."
  (gen/fmap (lambda (pair) (format (aref pair 0) (aref pair 1)))
            (gen/tuple (gen/elements formats) (go-jira-test-gen--phrase 1 3))))

(defun go-jira-test-gen--line (item)
  "Return a generator of one to six ITEMs joined by spaces."
  (gen/fmap (lambda (items) (string-join (append items nil) " "))
            (gen/vector item 1 6)))

(defun go-jira-test-gen--lines (line min max)
  "Return a generator of MIN to MAX LINEs joined by newlines."
  (gen/fmap (lambda (lines) (string-join (append lines nil) "\n"))
            (gen/vector line min max)))

(defun go-jira-test-gen--document (block)
  "Return a generator of one to five BLOCKs separated by blank lines.
A paragraph separates two lists: pandoc's Org writer puts one blank line
between them, as between items, so Org reads them as one list."
  (gen/fmap (lambda (blocks)
              (let ((list-p (lambda (b) (string-match-p "\\`\\(?:[*#-]\\|1\\.\\) " b))))
                (string-join (seq-mapcat (lambda (pair)
                                           (if (and (car pair) (funcall list-p (car pair))
                                                    (funcall list-p (cdr pair)))
                                               (list "ok" (cdr pair))
                                             (list (cdr pair))))
                                         (seq-mapn #'cons (cons nil (append blocks nil)) blocks))
                             "\n\n")))
            (gen/vector block 1 5)))

(defconst go-jira-test-gen--code-lines
  '("x = 1" "* item" "** item" "# not a list" "#+begin_src python" "my_var = f(a_b)"
    "x^2 and ~y~" "{color:red}" "  indented" "" "--flag ... \\n" "if (a) { b; }"
    "<tag> & 100%" "h1. not a heading" "|a|b|" "-- comment" "[not|a link]"
    "(re-search-forward \"\\\\(foo\\\\)\")" "echo !img.png! ??cite?? (x)"
    "{\"key\": \"value with \\\"quotes\\\"\"}" "$HOME C:\\temp")
  "Lines of code and noformat blocks, holding text that is markup elsewhere.")

(defconst go-jira-test-gen-code
  (go-jira-test-gen--lines (gen/elements go-jira-test-gen--code-lines) 1 4)
  "Generator of the code in a code block.")

(defconst go-jira-test-gen-project-key
  (gen/fmap (lambda (p) (apply #'string (aref p 0) (append (aref p 1) nil)))
            (gen/tuple (gen/elements (number-sequence ?A ?Z))
                       (gen/vector (gen/elements (append (number-sequence ?A ?Z) (number-sequence ?0 ?9) '(?_)))
                                   1 9)))
  "Generator of a Jira project key: a capital, then capitals, digits or underscores.")

(defconst go-jira-test-gen-text
  (gen/fmap (lambda (parts) (apply #'concat (append parts nil)))
            (gen/vector (gen/one-of
                         (list (gen/elements
                                '("*" "_" "-" "+" "^" "~" "??" "{{" "}}" "{code}" "{code:x}" "{noformat}"
                                  "{color:red}" "{color}" "[" "]" "|" "||" "!" "#" "h1. " "\n" "\n\n" " "
                                  "\\" "$" "#+begin_src x" "#+end_src" "#+begin_example" "#+ATTR_ORG: :width 1"
                                  "=" "/" "[[" "]]" "«" "»"))
                               gen/string-ascii
                               gen/string))
                        0 12))
  "Generator of text made of markup delimiters and any characters.")

;;;; Jira

(defconst go-jira-test-gen-jira-inline
  (gen/frequency
   (list (list 5 (go-jira-test-gen--word "\\(x)"))
         (list 3 (go-jira-test-gen--format
                  '("*%s*" "_%s_" "-%s-" "+%s+" "{{%s}}" "??%s??" "{color:red}%s{color}"
                    "[%s|https://example.com/a_b]")))
         (list 1 (gen/fmap (lambda (w) (format "x^%s^" w)) (gen/elements go-jira-test-gen--words)))
         (list 1 (gen/fmap (lambda (w) (format "H~%s~O" w)) (gen/elements go-jira-test-gen--words)))
         (list 1 (gen/elements '("[https://example.com/a_b]" "!pic.png!" "!pic.png|width=300!"
                                 "[~accountid:712020:99c3b288-ab63]" "[~j_smith]")))))
  "Generator of a word or an inline construct of Jira markup.")

(defconst go-jira-test-gen-jira-line (go-jira-test-gen--line go-jira-test-gen-jira-inline)
  "Generator of a line of Jira inline markup.")

(defun go-jira-test-gen--jira-list (bullet nested)
  "Return a generator of a Jira list of BULLET items, some NESTED under them."
  (gen/fmap (lambda (items)
              (string-join (seq-map-indexed
                            (lambda (item i)
                              (concat (if (and (< 0 i) (aref item 0)) nested bullet) " " (aref item 1)))
                            (append items nil))
                           "\n"))
            (gen/vector (gen/tuple gen/boolean go-jira-test-gen-jira-line) 1 4)))

(defconst go-jira-test-gen-jira-block
  (gen/frequency
   (list (list 6 go-jira-test-gen-jira-line)
         (list 2 (gen/fmap (lambda (p) (format "h%d. %s" (aref p 0) (aref p 1)))
                           (gen/tuple (gen/choose 1 6) (go-jira-test-gen--phrase 1 4))))
         (list 2 (go-jira-test-gen--jira-list "*" "**"))
         (list 2 (go-jira-test-gen--jira-list "#" "#*"))
         (list 1 (gen/fmap (lambda (p) (format "{code%s}\n%s\n{code}" (aref p 0) (aref p 1)))
                           (gen/tuple (gen/elements '("" ":python" ":json" ":bash"))
                                      (go-jira-test-gen--lines
                                       (gen/elements go-jira-test-gen--code-lines) 1 4))))
         (list 1 (gen/fmap (lambda (body) (format "{noformat}\n%s\n{noformat}" body))
                           (go-jira-test-gen--lines (gen/elements go-jira-test-gen--code-lines) 1 4)))
         (list 1 (gen/fmap (lambda (line) (concat "bq. " line)) go-jira-test-gen-jira-line))
         (list 1 (gen/fmap (lambda (rows)
                             (string-join (seq-map-indexed
                                           (lambda (row i)
                                             (let ((sep (if (zerop i) "||" "|")))
                                               (concat sep (string-join (append row nil) sep) sep)))
                                           (append rows nil))
                                          "\n"))
                           (gen/vector (gen/vector (gen/elements go-jira-test-gen--words) 2 2) 2 3)))))
  "Generator of a block of Jira markup.")

(defconst go-jira-test-gen-jira (go-jira-test-gen--document go-jira-test-gen-jira-block)
  "Generator of a Jira wiki markup document.")

;;;; Org

(defconst go-jira-test-gen-org-inline
  (gen/frequency
   (list (list 5 (go-jira-test-gen--word "(x)"))
         (list 3 (go-jira-test-gen--format
                  '("*%s*" "/%s/" "+%s+" "_%s_" "=%s=" "[[https://example.com/a_b][%s]]")))
         (list 1 (gen/fmap (lambda (w) (format "x^{%s}" w)) (gen/elements go-jira-test-gen--words)))
         (list 1 (gen/fmap (lambda (w) (format "H_{%s}O" w)) (gen/elements go-jira-test-gen--words)))
         (list 1 (gen/elements '("[[https://example.com/a_b]]" "[[file:pic.png]]"
                                 "[[jira-user:accountid:712020:99c3][@Collin Simon]]")))))
  "Generator of a word or an inline construct of Org.")

(defconst go-jira-test-gen-org-line (go-jira-test-gen--line go-jira-test-gen-org-inline)
  "Generator of a line of Org inline markup.")

(defun go-jira-test-gen--org-list (bullet)
  "Return a generator of an Org list whose items start with BULLET.
BULLET is \"-\" or \"1.\"; numbered items count up from 1."
  (gen/fmap (lambda (items)
              (string-join (seq-map-indexed
                            (lambda (item i)
                              (let ((b (if (equal bullet "-") "-" (format "%d." (1+ i)))))
                                (if (and (< 0 i) (aref item 0))
                                    (concat (make-string (1+ (length b)) ?\s) "- " (aref item 1))
                                  (concat b " " (aref item 1)))))
                            (append items nil))
                           "\n"))
            (gen/vector (gen/tuple gen/boolean go-jira-test-gen-org-line) 1 4)))

(defconst go-jira-test-gen-org-block
  (gen/frequency
   (list (list 6 go-jira-test-gen-org-line)
         (list 2 (gen/fmap (lambda (p) (format "%s %s" (make-string (aref p 0) ?*) (aref p 1)))
                           (gen/tuple (gen/choose 1 6) (go-jira-test-gen--phrase 1 4))))
         (list 2 (go-jira-test-gen--org-list "-"))
         (list 2 (go-jira-test-gen--org-list "1."))
         (list 1 (gen/fmap (lambda (p) (format "#+begin_src %s\n%s\n#+end_src" (aref p 0) (aref p 1)))
                           (gen/tuple (gen/elements '("python" "json" "bash"))
                                      (go-jira-test-gen--lines
                                       (gen/elements '("x = 1" "my_var = f(a_b)" "if (a) { b; }"
                                                       "--flag ... \\n" "<tag> & 100%" "  indented"))
                                       1 4))))
         (list 1 (gen/fmap (lambda (body) (format "#+begin_example\n%s\n#+end_example" body))
                           (go-jira-test-gen--lines (gen/elements '("x = 1" "plain text" "  indented"))
                                                    1 3)))
         (list 1 (gen/fmap (lambda (line) (format "#+begin_quote\n%s\n#+end_quote" line))
                           go-jira-test-gen-org-line))
         (list 1 (gen/fmap (lambda (rows)
                             (let ((lines (mapcar (lambda (row) (concat "| " (string-join (append row nil) " | ") " |"))
                                                  (append rows nil))))
                               (string-join (cons (car lines) (cons "|---+---|" (cdr lines))) "\n")))
                           (gen/vector (gen/vector (gen/elements go-jira-test-gen--words) 2 2) 2 3)))))
  "Generator of a block of Org.")

(defconst go-jira-test-gen-org (go-jira-test-gen--document go-jira-test-gen-org-block)
  "Generator of an Org document of the kinds go-jira converts.")

(provide 'go-jira-test-gen)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; go-jira-test-gen.el ends here
