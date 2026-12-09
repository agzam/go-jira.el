;;; go-jira-markup-tests.el --- Tests for go-jira-markup -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2024 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 06, 2024
;; Keywords: tools jira
;; Homepage: https://github.com/agzam/go-jira.el
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Tests for JIRA markup to Org-mode conversion (Pandoc-based)
;;
;;; Code:

(require 'buttercup)
(require 'org)
(require 'test-check)
(require 'go-jira-markup)
(require 'go-jira-test-gen)

(describe "go-jira-markup-to-org"

  (describe "nested lists - numbered with bullets"

    (it "converts numbered list with nested bullets"
      (let ((input "# Item 1
# Item 2
# Item 3 with sub-items:
#* Sub-item A
#* Sub-item B
# Item 4
# Item 5"))
        (let ((result (go-jira-markup-to-org input)))
          ;; Pandoc separates list items with blank lines (standard Org style)
          (expect result :to-match "^1\\. Item 1")
          (expect result :to-match "^2\\. Item 2")
          (expect result :to-match "^3\\. Item 3 with sub-items:")
          (expect result :to-match "Sub-item A")
          (expect result :to-match "Sub-item B")
          (expect result :to-match "^4\\. Item 4")
          (expect result :to-match "^5\\. Item 5"))))

    (it "preserves nested bullet items under numbered items"
      (let* ((input "# Top item
#* Sub A
#* Sub B
# Next item")
             (result (go-jira-markup-to-org input)))
        (expect result :to-match "1\\. Top item")
        (expect result :to-match "Sub A")
        (expect result :to-match "Sub B")
        (expect result :to-match "2\\. Next item")))

    (it "handles deep nesting with ##"
      (let* ((input "# Level 1
## Level 2
## Level 2b
# Level 1b")
             (result (go-jira-markup-to-org input)))
        (expect result :to-match "1\\. Level 1")
        (expect result :to-match "Level 2")
        (expect result :to-match "Level 2b")
        (expect result :to-match "Level 1b"))))

  (describe "deeply nested lists"

    (it "converts three-level nested bulleted list"
      (let ((result (go-jira-markup-to-org "* One\n** Two\n*** Three")))
        (expect result :to-match "^- One")
        (expect result :to-match "- Two")
        (expect result :to-match "- Three")))

    (it "does not confuse three asterisks with org headings"
      (let ((result (go-jira-markup-to-org "* Item\n** Sub-item\n*** Sub-sub-item")))
        (expect result :to-match "^- Item")
        (expect result :to-match "- Sub-item")
        (expect result :to-match "- Sub-sub-item")
        ;; Should NOT have raw *** that look like headings
        (expect result :not :to-match "^\\*\\*\\*"))))

  (describe "basic inline formatting"

    (it "converts inline code"
      ;; Pandoc uses =code= (Org verbatim) instead of ~code~ (Org code)
      ;; Both are valid Org-mode inline code markup
      (expect (go-jira-markup-to-org "Some {{code}} here")
              :to-match "=code="))

    (it "converts bold text"
      (expect (go-jira-markup-to-org "Some *bold* text")
              :to-match "\\*bold\\*"))

    (it "converts italic text"
      (expect (go-jira-markup-to-org "Some _italic_ text")
              :to-match "/italic/"))

    (it "converts strikethrough text"
      (expect (go-jira-markup-to-org "Some -strikethrough- text")
              :to-match "\\+strikethrough\\+"))

    (it "converts underline/insert text"
      (expect (go-jira-markup-to-org "Some +underlined+ text")
              :to-match "_underlined_")))

  (describe "headings"

    (it "converts h1 to level-1 Org heading"
      (let ((result (go-jira-markup-to-org "h1. Main heading")))
        (expect result :to-match "^\\* Main heading")))

    (it "converts h2 to level-2 Org heading"
      (let ((result (go-jira-markup-to-org "h2. Sub heading")))
        (expect result :to-match "^\\*\\* Sub heading")))

    (it "converts h3 to level-3 Org heading"
      (let ((result (go-jira-markup-to-org "h3. Run linter")))
        (expect result :to-match "^\\*\\*\\* Run linter")))

    (it "converts h4-h6 to Org headings"
      (let ((result4 (go-jira-markup-to-org "h4. Details"))
            (result5 (go-jira-markup-to-org "h5. More"))
            (result6 (go-jira-markup-to-org "h6. Even more")))
        (expect result4 :to-match "^\\*\\*\\*\\* Details")
        (expect result5 :to-match "^\\*\\*\\*\\*\\* More")
        (expect result6 :to-match "^\\*\\*\\*\\*\\*\\* Even more"))))

  (describe "code blocks"

    (it "converts code blocks with language"
      (let ((result (go-jira-markup-to-org "{code:java}\npublic class Test {}\n{code}")))
        (expect result :to-match "#\\+begin_src java")
        (expect result :to-match "public class Test {}")
        (expect result :to-match "#\\+end_src")))

    (it "converts code blocks without language"
      (let ((result (go-jira-markup-to-org "{code}\nsome code\n{code}")))
        ;; Pandoc guesses java for unspecified language, but the important
        ;; thing is it becomes a src block
        (expect result :to-match "#\\+begin_src")
        (expect result :to-match "some code")
        (expect result :to-match "#\\+end_src")))

    (it "converts noformat blocks to example blocks"
      (let ((result (go-jira-markup-to-org "{noformat}\nsome text\n{noformat}")))
        (expect result :to-match "#\\+begin_example")
        (expect result :to-match "some text")
        (expect result :to-match "#\\+end_example"))))

  (describe "quote blocks"

    (it "converts {quote} blocks"
      (let ((result (go-jira-markup-to-org "{quote}\nsome quote\n{quote}")))
        (expect result :to-match "#\\+begin_quote")
        (expect result :to-match "some quote")
        (expect result :to-match "#\\+end_quote")))

    (it "converts bq. syntax"
      (let ((result (go-jira-markup-to-org "bq. single line quote")))
        (expect result :to-match "#\\+begin_quote")
        (expect result :to-match "single line quote")
        (expect result :to-match "#\\+end_quote")))

    (it "handles quote-wrapped noformat blocks"
      ;; Pandoc faithfully nests these (quote containing example)
      ;; which is correct Org structure
      (let ((result (go-jira-markup-to-org "{quote}\n{noformat}\ncode here\n{noformat}\n{quote}")))
        (expect result :to-match "#\\+begin_quote")
        (expect result :to-match "#\\+begin_example")
        (expect result :to-match "code here")
        (expect result :to-match "#\\+end_example")
        (expect result :to-match "#\\+end_quote")))

    (it "handles quote-wrapped code blocks"
      (let ((result (go-jira-markup-to-org "{quote}\n{code:python}\nprint('hello')\n{code}\n{quote}")))
        (expect result :to-match "#\\+begin_quote")
        (expect result :to-match "#\\+begin_src python")
        (expect result :to-match "print('hello')")
        (expect result :to-match "#\\+end_src")
        (expect result :to-match "#\\+end_quote"))))

  (describe "block content escaping"

    (it "escapes asterisk lines in noformat blocks"
      (let ((result (go-jira-markup-to-org "{noformat}\n* line 1\n* line 2\n{noformat}")))
        (expect result :to-match "#\\+begin_example")
        (expect result :to-match ",\\* line 1")
        (expect result :to-match ",\\* line 2")
        (expect result :to-match "#\\+end_example")))

    (it "escapes asterisk lines in code blocks"
      (let ((result (go-jira-markup-to-org "{code:python}\n* item1\n** item2\n{code}")))
        (expect result :to-match ",\\* item1")
        (expect result :to-match ",\\*\\* item2")))

    (it "escapes #+ lines in noformat blocks"
      (let ((result (go-jira-markup-to-org "{noformat}\n#+begin_src python\nfoo\n#+end_src\n{noformat}")))
        (expect result :to-match "#\\+begin_example")
        (expect result :to-match ",#\\+begin_src python")
        (expect result :to-match ",#\\+end_src")
        (expect result :to-match "#\\+end_example"))))

  (describe "links and images"

    (it "converts links with text"
      (let ((result (go-jira-markup-to-org "[link text|https://example.com]")))
        (expect result :to-match "\\[\\[https://example.com\\]\\[link text\\]\\]")))

    (it "converts plain URL links"
      (let ((result (go-jira-markup-to-org "[https://example.com]")))
        (expect result :to-match "https://example.com")))

    (it "converts images"
      (let ((result (go-jira-markup-to-org "!image.png!")))
        (expect result :to-match "\\[\\[file:image.png\\]\\]"))))

  (describe "tables"

    (it "converts tables with headers"
      (let ((result (go-jira-markup-to-org "||Header 1||Header 2||\n|Cell 1|Cell 2|")))
        (expect result :to-match "Header 1")
        (expect result :to-match "Header 2")
        (expect result :to-match "Cell 1")
        (expect result :to-match "Cell 2")
        ;; Should have separator line
        (expect result :to-match "---"))))

  (describe "color markup"

    (it "preserves color markup through round-trip"
      (let ((result (go-jira-markup-to-org "{color:red}colored text{color}")))
        (expect result :to-match "colored text")
        ;; Color is preserved as literal text for round-trip fidelity
        (expect result :to-match "{color:red}")
        (expect result :to-match "{color}")))))

(describe "go-jira-markup-from-org"

  (describe "headings"

    (it "converts Org headings to Jira headings"
      (expect (go-jira-markup-from-org "* Main heading")
              :to-match "^h1\\. .*Main heading"))

    (it "converts multiple heading levels"
      (let ((result (go-jira-markup-from-org "* Title\n** Subtitle")))
        (expect result :to-match "^h1\\. .*Title")
        (expect result :to-match "^h2\\. .*Subtitle")))

    (it "does not add {anchor:} markers"
      (expect (go-jira-markup-from-org "* Heading")
              :not :to-match "{anchor:")))

  (describe "inline formatting"

    (it "converts bold"
      (expect (go-jira-markup-from-org "Some *bold* text") :to-match "\\*bold\\*"))

    (it "converts italic"
      (expect (go-jira-markup-from-org "Some /italic/ text") :to-match "_italic_"))

    (it "converts strikethrough"
      (expect (go-jira-markup-from-org "Some +strikethrough+ text") :to-match "-strikethrough-"))

    (it "converts inline verbatim"
      (expect (go-jira-markup-from-org "Some =code= text") :to-match "{{code}}")))

  (describe "code blocks"

    (it "converts src blocks with language"
      (let ((result (go-jira-markup-from-org "#+begin_src python\ndef hello():\n    pass\n#+end_src")))
        (expect result :to-match "{code:python}")
        (expect result :to-match "def hello")
        (expect result :to-match "{code}")))

    (it "converts example blocks to noformat"
      (let ((result (go-jira-markup-from-org "#+begin_example\nsome text\n#+end_example")))
        (expect result :to-match "{noformat}")
        (expect result :to-match "some text"))))

  (describe "lists"

    (it "converts numbered lists"
      (let ((result (go-jira-markup-from-org "1. Item 1\n2. Item 2\n3. Item 3")))
        (expect result :to-match "^# Item 1")
        (expect result :to-match "^# Item 2")
        (expect result :to-match "^# Item 3")))

    (it "converts bulleted lists"
      (let ((result (go-jira-markup-from-org "- Item A\n- Item B")))
        (expect result :to-match "^\\* Item A")
        (expect result :to-match "^\\* Item B")))

    (it "converts nested bulleted lists"
      (let ((result (go-jira-markup-from-org "- One\n  - Two\n    - Three")))
        (expect result :to-match "^\\* One")
        (expect result :to-match "^\\*\\* Two")
        (expect result :to-match "^\\*\\*\\* Three"))))

  (describe "links"

    (it "converts org links to Jira links"
      (let ((result (go-jira-markup-from-org "[[https://example.com][link text]]")))
        (expect result :to-match "\\[link text|https://example.com\\]")))

    (it "converts plain org links"
      (let ((result (go-jira-markup-from-org "[[https://example.com]]")))
        (expect result :to-match "https://example.com"))))

  (describe "tables"

    (it "converts org tables to Jira tables"
      (let ((result (go-jira-markup-from-org "| H1 | H2 |\n|----+----|\n| C1 | C2 |")))
        (expect result :to-match "||.*H1.*||.*H2.*||")
        (expect result :to-match "|.*C1.*|.*C2.*|")))))

(describe "Code blocks with complex JSON content"

  (describe "Code blocks without language (NOLANG marker handling)"

    (it "removes NOLANG marker from final output"
      (let* ((input "{code}\nplain code\n{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        ;; NOLANG is an internal marker - should never appear in output
        (expect back :not :to-match "NOLANG")
        (expect (string-trim back) :to-equal (string-trim input))))

    (it "handles NOLANG through multiple round-trips"
      (let* ((input "{code}\nsome code\nmore lines\n{code}")
             (org1 (go-jira-markup-to-org input))
             (jira1 (go-jira-markup-from-org org1))
             (org2 (go-jira-markup-to-org jira1))
             (jira2 (go-jira-markup-from-org org2))
             (org3 (go-jira-markup-to-org jira2))
             (jira3 (go-jira-markup-from-org org3)))
        ;; NOLANG should NEVER leak into any output
        (expect jira1 :not :to-match "NOLANG")
        (expect jira2 :not :to-match "NOLANG")
        (expect jira3 :not :to-match "NOLANG")
        ;; Output should stabilize
        (expect (string-trim jira3) :to-equal (string-trim jira2)))))

  (describe "Edge cases with special characters"

    (it "handles empty code blocks"
      (let* ((input "{code:python}\n\n{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect (string-trim back) :to-match "{code:python}")
        (expect back :not :to-match "NOLANG")))

    (it "handles code blocks with only whitespace"
      (let* ((input "{code}\n   \n\t\n{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect back :not :to-match "NOLANG"))))

  (describe "Simulated edit flow with JSON encoding"

    (it "survives JSON encoding and decoding"
      (let* ((org-text "#+begin_src json\n{\n  \"test\": \"value\"\n}\n#+end_src")
             (jira-text (go-jira-markup-from-org org-text))
             ;; Simulate JSON encoding (what happens in go-jira-edit-submit)
             (json-string (json-encode (list :description jira-text)))
             ;; Simulate JSON decoding (what go-jira CLI would do)
             (decoded (let ((json-object-type 'plist))
                        (plist-get (json-read-from-string json-string) :description))))
        ;; Decoded text should match original jira text
        (expect decoded :to-equal jira-text)
        ;; Should not have escaped newlines or backslashes
        (expect decoded :not :to-match "\\\\n")
        (expect decoded :not :to-match "\\\\\\\\")
        ;; Should not have NOLANG
        (expect decoded :not :to-match "NOLANG")))

    (it "handles complex JSON through full edit cycle"
      (let* ((org-text "#+begin_src json\n{\n  \"completionState\": \"FAILED\",\n  \"nested\": {\n    \"key\": \"value\"\n  }\n}\n#+end_src")
             (jira-text (go-jira-markup-from-org org-text))
             (json-string (json-encode (list :fields (list :description jira-text))))
             (decoded (let ((json-object-type 'plist))
                        (plist-get (plist-get (json-read-from-string json-string) :fields) :description)))
             ;; Convert back to org (simulating next edit)
             (org-again (go-jira-markup-to-org decoded))
             ;; Convert to jira again
             (jira-again (go-jira-markup-from-org org-again)))
        ;; Should not have any corruption
        (expect jira-again :not :to-match "\\\\n")
        (expect jira-again :not :to-match "\\\\\\\\")
        (expect jira-again :not :to-match "NOLANG")
        ;; Should match original (normalized)
        (expect (string-trim jira-again) :to-equal (string-trim jira-text))))))

(describe "Compact code blocks (no newlines between tags and content)"

  (describe "SAC-30260 pattern: {code:lang}content{code}"

    (it "normalizes JSON crammed on one line"
      (let* ((input "{code:json}{\"key\": \"value\"}{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect org :to-match "#\\+begin_src json")
        (expect org :to-match "\"key\"")
        (expect (string-trim back) :to-match "{code:json}")
        (expect back :to-match "\"key\"")))

    (it "normalizes Python with no newline after opener"
      (let* ((input "{code:python}def my_func():\n    return True{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect org :to-match "#\\+begin_src python")
        (expect org :to-match "my_func")
        (expect back :to-match "{code:python}")
        (expect back :to-match "my_func")))

    (it "normalizes {code} without language crammed on one line"
      (let* ((input "{code}plain block no lang{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect org :to-match "#\\+begin_src")
        (expect org :to-match "plain block")
        (expect back :not :to-match "NOLANG")
        (expect back :to-match "plain block")))

    (it "does not break blocks that already have newlines"
      (let* ((input "{code:bash}\necho hello\n{code}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect (string-trim back) :to-equal (string-trim input)))))

  (describe "Mixed compact and normal blocks in one document"

    (it "handles compact + normal + compact in sequence"
      (let* ((input "Text before.\n\n{code:json}{\"a\": 1}{code}\n\nMiddle text.\n\n{code:python}\ndef normal():\n    pass\n{code}\n\n{code:bash}echo compact{code}\n\nEnd.")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect back :to-match "\"a\"")
        (expect back :to-match "normal")
        (expect back :to-match "compact")
        (expect back :to-match "Text before")
        (expect back :to-match "End")))

    (it "round-trips multiple compact blocks idempotently"
      (let* ((input "{code:json}{\"x\": 1}{code}\n\n{code:python}def f(): pass{code}\n\n{code}no lang{code}")
             (org1 (go-jira-markup-to-org input))
             (jira1 (go-jira-markup-from-org org1))
             (org2 (go-jira-markup-to-org jira1))
             (jira2 (go-jira-markup-from-org org2)))
        (expect (string-trim jira2) :to-equal (string-trim jira1))
        (expect jira1 :not :to-match "NOLANG")))))

(describe "Code blocks: inline {{code}} mixed with block {code}"

  (it "does not corrupt inline {{code}} when block code follows"
    (let* ((input "Use {{my_func()}} for this.\n\n{code:python}\ndef my_func():\n    return 1\n{code}")
           (org (go-jira-markup-to-org input))
           (back (go-jira-markup-from-org org)))
      (expect back :to-match "{{my_func()}}")
      (expect back :to-match "{code:python}")
      (expect back :to-match "def my_func")))

  (it "preserves inline {{code}} adjacent to text"
    (let* ((input "Call {{run_task()}} then {{check_status()}} for results.")
           (org (go-jira-markup-to-org input))
           (back (go-jira-markup-from-org org)))
      (expect back :to-match "{{run_task()}}")
      (expect back :to-match "{{check_status()}}")))

  (it "handles document with only inline {{code}} and no block code"
    (let* ((input "Use {{foo_bar}} and {{baz_qux}} in your config.")
           (org (go-jira-markup-to-org input))
           (back (go-jira-markup-from-org org)))
      (expect back :to-match "foo_bar")
      (expect back :to-match "baz_qux"))))

(describe "Code blocks: back-to-back and consecutive"

  (it "handles two code blocks separated by single newline"
    (let* ((input "{code:python}\nfoo\n{code}\n{code:bash}\nbar\n{code}")
           (org (go-jira-markup-to-org input))
           (back (go-jira-markup-from-org org)))
      (expect (string-trim back) :to-equal (string-trim input))))

  (it "handles NOLANG block between two language blocks"
    (let* ((input "{code:python}\nfoo\n{code}\n\n{code}\nplain\n{code}\n\n{code:bash}\nbar\n{code}")
           (org (go-jira-markup-to-org input))
           (back (go-jira-markup-from-org org)))
      (expect back :to-match "{code:python}")
      (expect back :to-match "{code:bash}")
      (expect back :not :to-match "NOLANG")
      ;; The plain block should be {code}...{code}
      (expect back :to-match "plain"))))

(describe "Underscores in words (variable names, file paths, identifiers)"

  (describe "Edge cases"

    (it "handles URLs with underscores"
      (let* ((input "Link: https://example.com/api/user_profile?param_name=value")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect back :to-match "user_profile")
        (expect back :to-match "param_name")))

    (it "handles email addresses with underscores"
      (let* ((input "Contact: john_doe@example.com and jane_smith@test.org")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect back :to-match "john_doe")
        (expect back :to-match "jane_smith")))

    (it "handles mixed underscores and dashes"
      (let* ((input "Variables: my-kebab-case and my_snake_case and camelCase")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect back :to-match "my-kebab-case")
        (expect back :to-match "my_snake_case")))



    (it "handles underscores in inline code"
      (let* ((input "Use {{my_function()}} to call {{another_func}}")
             (org (go-jira-markup-to-org input))
             (back (go-jira-markup-from-org org)))
        (expect back :to-match "my_function")
        (expect back :to-match "another_func")))))

(describe "go-jira-markup--find-pandoc"

  (it "finds pandoc executable"
    (expect (go-jira-markup--find-pandoc) :to-match "pandoc"))

  (it "caches the result"
    (let ((go-jira-markup--pandoc-exe nil))
      (go-jira-markup--find-pandoc)
      (expect go-jira-markup--pandoc-exe :not :to-be nil))))

;;; Image attachment support

(describe "Image attachments in Jira markup"

  (describe "Jira→Org: basic image conversion"

    (it "converts bare image reference to file link"
      (let ((result (go-jira-markup-to-org "!screenshot.png!")))
        (expect result :to-match "\\[\\[file:screenshot.png\\]\\]")))

    (it "converts image with attributes to file link"
      (let ((result (go-jira-markup-to-org "!image.png|width=535,alt=\"my image\"!")))
        (expect result :to-match "\\[\\[file:image.png\\]\\]")))

    (it "inserts #+ATTR_ORG :width when width attribute is present"
      (let ((result (go-jira-markup-to-org "!image.png|width=535!")))
        (expect result :to-match "#\\+ATTR_ORG: :width 535")
        (expect result :to-match "\\[\\[file:image.png\\]\\]")))

    (it "does not insert #+ATTR_ORG when no width attribute"
      (let ((result (go-jira-markup-to-org "!image.png!")))
        (expect result :not :to-match "ATTR_ORG")))

    (it "preserves external URL images (http)"
      (let ((result (go-jira-markup-to-org "!http://example.com/pic.png!")))
        (expect result :to-match "http://example.com/pic.png"))))

  (describe "Jira→Org: image path rewriting with attachment map"

    (it "rewrites filename to cache path when attachment map is bound"
      (let* ((go-jira-markup--attachment-map
              '(("image.png" . (:id "12345" :attrs nil
                                :cache-path "/tmp/test-cache/12345/image.png"))))
             (result (go-jira-markup-to-org "!image.png!")))
        (expect result :to-match "/tmp/test-cache/12345/image.png")))

    (it "preserves width attribute when rewriting to cache path"
      (let* ((go-jira-markup--attachment-map
              '(("photo.jpg" . (:id "99" :attrs nil
                                :cache-path "/tmp/cache/99/photo.jpg"))))
             (result (go-jira-markup-to-org "!photo.jpg|width=300!")))
        (expect result :to-match "#\\+ATTR_ORG: :width 300")
        (expect result :to-match "/tmp/cache/99/photo.jpg")))

    (it "leaves unknown filenames as bare names"
      (let* ((go-jira-markup--attachment-map
              '(("known.png" . (:id "1" :attrs nil :cache-path "/tmp/1/known.png"))))
             (result (go-jira-markup-to-org "!unknown.png!")))
        (expect result :to-match "\\[\\[file:unknown.png\\]\\]")
        (expect result :not :to-match "/tmp/"))))

  (describe "Org→Jira: image path restoration"

    (it "converts cached image path back to bare filename"
      (let ((result (go-jira-markup-from-org
                     "[[file:/tmp/cache/12345/screenshot.png]]")))
        (expect result :to-match "!screenshot.png!")))

    (it "restores width attribute from #+ATTR_ORG"
      (let ((result (go-jira-markup-from-org
                     "#+ATTR_ORG: :width 535\n[[file:/tmp/cache/12345/image.png]]")))
        (expect result :to-match "!image.png|width=535!")))

    (it "converts bare filename image link back correctly"
      (let ((result (go-jira-markup-from-org "[[file:photo.jpg]]")))
        (expect result :to-match "!photo.jpg!")))

    (it "does not mangle non-image file links"
      (let ((result (go-jira-markup-from-org "[[file:document.pdf]]")))
        ;; PDF is not an image extension, should pass through to Pandoc
        (expect result :not :to-match "!document.pdf!"))))

  (describe "Image round-trip: Jira→Org→Jira"

    (it "round-trips image with cache path rewriting"
      (let* ((go-jira-markup--attachment-map
              '(("image.png" . (:id "12345" :attrs nil
                                :cache-path "/tmp/cache/12345/image.png"))))
             (jira "!image.png|width=400!")
             (org (go-jira-markup-to-org jira))
             (jira-back (go-jira-markup-from-org org)))
        (expect org :to-match "/tmp/cache/12345/image.png")
        (expect org :to-match "#\\+ATTR_ORG: :width 400")
        (expect jira-back :to-match "!image.png|width=400!")))

    (it "round-trips image in comment body with surrounding markup"
      (let* ((jira (concat "rejecting this as it's no longer reproducible:\n\n"
                           "!image-20260128-204716.png|width=793,alt=\"image-20260128-204716.png\"!"))
             (org (go-jira-markup-to-org jira))
             (jira-back (go-jira-markup-from-org org)))
        (expect jira-back :to-match "!image-20260128-204716.png|width=793!")))))

(describe "User mentions"
  :var (names)
  (before-each
    (setq names (make-hash-table :test 'equal))
    (puthash "accountid:712020:99c3" "Collin Simon" names))

  (it "shows a mention as a link that holds the account ID and shows the name"
    (let ((go-jira-markup--user-names names))
      (expect (go-jira-markup-to-org "Hi [~accountid:712020:99c3], see this.")
              :to-equal "Hi [[jira-user:accountid:712020:99c3][@Collin Simon]], see this.")))

  (it "shows the text after ~ when the name is unknown"
    (expect (go-jira-markup-to-org "Ask [~accountid:712020:99c3] or [~jsmith]")
            :to-equal (concat "Ask [[jira-user:accountid:712020:99c3][@accountid:712020:99c3]]"
                              " or [[jira-user:jsmith][@jsmith]]")))

  (it "keeps a name that ends in a bracket inside the link"
    (puthash "accountid:x" "Ann [ops]" names)
    (let* ((org (let ((go-jira-markup--user-names names)) (go-jira-markup-to-org "[~accountid:x] ok")))
           (link (with-temp-buffer
                   (org-mode)
                   (insert org)
                   (goto-char 3)
                   (org-element-context))))
      (expect (org-element-property :path link) :to-equal "accountid:x")
      (expect (go-jira-markup-from-org org) :to-equal "[~accountid:x] ok")))

  (it "does not read two mentions in a row as a subscript"
    (expect (go-jira-markup-from-org (go-jira-markup-to-org "[~accountid:a1][~accountid:b2] adjacent"))
            :to-equal "[~accountid:a1][~accountid:b2] adjacent"))

  (it "leaves a mention in a code block as it is"
    (expect (go-jira-markup-to-org "{code}\n[~accountid:712020:99c3]\n{code}")
            :to-equal "#+begin_src NOLANG\n[~accountid:712020:99c3]\n#+end_src"))

  (it "sends a mention link back as the mention, whatever it shows"
    (expect (go-jira-markup-from-org
             "*[[jira-user:accountid:712020:99c3][@Collin]]* and [[jira-user:jsmith]] here")
            :to-equal "*[~accountid:712020:99c3]* and [~jsmith] here"))

  (it "sends a mention back unchanged after a view"
    ;; An edited comment goes back through this round trip.
    (let ((jira "Thanks [~accountid:712020:99c3], cc [~jsmith].\n\n* [~accountid:712020:99c3] to check"))
      (expect (go-jira-markup-from-org (let ((go-jira-markup--user-names names))
                                         (go-jira-markup-to-org jira)))
              :to-equal jira))))

;;; Properties over generated documents

(defun go-jira-markup-tests--src-code (org)
  "Return the code of ORG, a single src block, with Org's comma escapes removed."
  (when (string-match "\\`#\\+begin_src[^\n]*\n\\(\\(?:.\\|\n\\)*?\\)\n?#\\+end_src\\'" org)
    (org-unescape-code-in-string (match-string 1 org))))

(describe "go-jira-markup properties"

  (it "keeps the Org view of a Jira document through a save that changes nothing"
    ;; A title-only edit sends the description back through this round trip.
    (tc/checking "Jira view survives a save" 40 [jira go-jira-test-gen-jira]
      (let ((org (go-jira-markup-to-org jira)))
        (expect (go-jira-markup-to-org (go-jira-markup-from-org org)) :to-equal org))))

  (it "sends the Jira it wrote for an Org document again after a view"
    (tc/checking "posted Org survives a view" 40 [org go-jira-test-gen-org]
      (let ((jira (go-jira-markup-from-org org)))
        (expect (go-jira-markup-from-org (go-jira-markup-to-org jira)) :to-equal jira))))

  (it "shows the code of a Jira code block unchanged"
    (tc/checking "code in the view" 50 [lang (gen/elements '("" ":python" ":elisp"))
                                       code go-jira-test-gen-code]
      (expect (go-jira-markup-tests--src-code
               (go-jira-markup-to-org (format "{code%s}\n%s\n{code}" lang code)))
              :to-equal code)))

  (it "sends the code of an Org src block unchanged"
    (tc/checking "code sent" 50 [code go-jira-test-gen-code]
      (expect (go-jira-markup-from-org
               (format "#+begin_src python\n%s\n#+end_src" (org-escape-code-in-string code)))
              :to-equal (format "{code:python}\n%s\n{code}" code))))

  (it "converts any text without signaling or returning pandoc's warnings"
    (tc/checking "any text" 40 [text go-jira-test-gen-text]
      (dolist (out (list (go-jira-markup-to-org text) (go-jira-markup-from-org text)))
        (expect (or out "") :not :to-match "\\[WARNING\\]\\|pandoc:")))))

(describe "go-jira-markup cases the properties found"

  (it "keeps headings below level 3"
    (expect (go-jira-markup-from-org "**** alpha") :to-equal "h4. alpha"))

  (it "drops the width of an image inside a list item rather than send the attribute line"
    (expect (go-jira-markup-to-org "* !pic.png|width=300!") :to-equal "- [[file:pic.png]]"))

  (it "writes one attribute line for an image shown twice"
    (expect (go-jira-markup-to-org "!pic.png|width=300! alpha\n\n!pic.png|width=300!")
            :to-equal "[[file:pic.png]] alpha\n\n#+ATTR_ORG: :width 300\n[[file:pic.png]]"))

  (it "keeps backslashes and dollar signs in Org text"
    (expect (go-jira-markup-from-org "C:\\temp\\new and \\d+") :to-equal "C:\\temp\\new and \\d\\+")
    (expect (go-jira-markup-from-org "uses $name$ and $5 and $^$") :to-equal "uses $name$ and $5 and $^$"))

  (it "reads the escapes pandoc writes for +, ~ and | as the characters"
    (expect (go-jira-markup-to-org "C\\+\\+ and \\~/path and cat x \\| grep y")
            :to-equal "C++ and ~/path and cat x | grep y"))

  (it "keeps a block after a list out of the list"
    (expect (go-jira-markup-from-org "- alpha\n\n#+begin_example\nx = 1\n#+end_example")
            :to-equal "* alpha\n\n{noformat}\nx = 1\n{noformat}"))

  (it "keeps a blank line that is all of a noformat block"
    (expect (go-jira-markup-from-org "#+begin_example\n\n#+end_example") :to-equal "{noformat}\n\n{noformat}"))

  (it "keeps escaped parens in code and the escape that stops a Jira icon"
    (expect (go-jira-markup-from-org "#+begin_src elisp\n(re-search-forward \"\\\\(foo\\\\)\")\n#+end_src")
            :to-equal "{code:elisp}\n(re-search-forward \"\\\\(foo\\\\)\")\n{code}")
    (expect (go-jira-markup-from-org "option (x) or f(a)") :to-equal "option \\(x) or f(a)"))

  (it "keeps the indentation of code"
    (expect (go-jira-markup-from-org "#+begin_src python\n  indented\n#+end_src")
            :to-equal "{code:python}\n  indented\n{code}"))

  (it "leaves a caret or an underscore without braces alone"
    (expect (go-jira-markup-from-org "x^2 and a_b") :to-equal "x^2 and a_b"))

  (it "keeps superscript within a line and without spaces"
    (expect (go-jira-markup-to-org "* x^2\n\nx^alpha^ and x^2 and y^3")
            :to-equal "- x^2\n\nx^{alpha} and x^2 and y^3"))

  (it "keeps a color tag inside a code block from pairing with a later one"
    (expect (go-jira-markup-to-org "{noformat}\n{color:red}\n{noformat}\n\n* {color:red}alpha{color}")
            :to-equal "#+begin_example\n{color:red}\n#+end_example\n\n- {color:red}alpha{color}")
    (expect (go-jira-markup-from-org "#+begin_example\n{color:red}\n#+end_example\n\n- {color:red}alpha{color}")
            :to-equal "{noformat}\n{color:red}\n{noformat}\n* {color:red}alpha{color}"))

  (it "drops the zero-width space pandoc puts before a # or * that starts an Org line"
    (expect (go-jira-markup-from-org "\u200b#1") :to-equal "#1")
    (expect (go-jira-markup-from-org "#+begin_quote\n\u200b#1\n#+end_quote") :to-equal "bq. #1")
    (expect (go-jira-markup-from-org "#+begin_quote\n\u200b* x\n#+end_quote") :to-equal "bq. \\* x")))

(provide 'go-jira-markup-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("tc/" . "test-check-"))
;; End:
;;; go-jira-markup-tests.el ends here
