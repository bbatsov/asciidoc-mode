;;; asciidoc-mode-test.el --- Tests for asciidoc-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Buttercup test suite for asciidoc-mode.

;;; Code:

(require 'test-helper)

;;; Font-lock query validation

(describe "Font-lock: query validation"
  (it "validates every query against its grammar"
    (asciidoc-test-assume-grammars)
    (expect asciidoc--font-lock-settings :not :to-be nil)
    (dolist (setting asciidoc--font-lock-settings)
      (let* ((query (car setting))
             (language (treesit-query-language query))
             (feature (nth 2 setting)))
        ;; Query directly so Emacs cannot skip disabled font-lock rules.
        (with-temp-buffer
          (let ((parser (treesit-parser-create language)))
            (condition-case err
                (treesit-query-capture (treesit-parser-root-node parser) query)
              (treesit-query-error
               (buttercup-fail "Invalid %s query for %s: %s"
                              feature language
                              (error-message-string err))))))))))

;;; Mode activation

(describe "Mode activation"
  (it "associates .adoc files with asciidoc-mode"
    (let ((entry (assoc "\\.adoc\\'" auto-mode-alist)))
      (expect entry :not :to-be nil)
      (expect (cdr entry) :to-be 'asciidoc-mode)))

  (it "associates .asciidoc files with asciidoc-mode"
    (let ((entry (assoc "\\.asciidoc\\'" auto-mode-alist)))
      (expect entry :not :to-be nil)
      (expect (cdr entry) :to-be 'asciidoc-mode)))

  (it "derives from text-mode"
    (with-asciidoc-buffer ""
      (expect (derived-mode-p 'text-mode) :to-be-truthy)))

  (it "sets comment-start"
    (with-asciidoc-buffer ""
      (expect comment-start :to-equal "// ")))

  (it "enables outline-minor-mode"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer ""
      (expect outline-minor-mode :to-be-truthy))))

;;; Font-lock: headings

(describe "Font-lock: headings"
  (it "fontifies document title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= Document Title\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-document-title-face)))

  (it "fontifies level-1 title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "== Section 1\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-title-1-face)))

  (it "fontifies level-2 title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "== Section 1\n\n=== Section 2\n"
      (search-forward "=== Section 2")
      (expect (asciidoc-test-face-at (match-beginning 0))
              :to-equal 'asciidoc-title-2-face)))

  (it "fontifies level-3 title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "== Section 1\n\n=== Section 2\n\n==== Section 3\n"
      (search-forward "==== Section 3")
      (expect (asciidoc-test-face-at (match-beginning 0))
              :to-equal 'asciidoc-title-3-face)))

  (it "fontifies level-4 title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        (concat "== Section 1\n\n=== Section 2\n\n==== Section 3\n\n"
                "===== Section 4\n")
      (search-forward "===== Section 4")
      (expect (asciidoc-test-face-at (match-beginning 0))
              :to-equal 'asciidoc-title-4-face)))

  (it "fontifies level-5 title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        (concat "== Section 1\n\n=== Section 2\n\n==== Section 3\n\n"
                "===== Section 4\n\n====== Section 5\n")
      (search-forward "====== Section 5")
      (expect (asciidoc-test-face-at (match-beginning 0))
              :to-equal 'asciidoc-title-5-face)))

  (it "does not bleed the title face onto header attribute lines"
    (asciidoc-test-assume-grammars)
    ;; The grammar nests document attributes inside `document_title'; the
    ;; title face must not cover the `:name: value' lines below the title.
    (with-fontified-asciidoc-buffer "= Title\n:author: Jane\n\nBody.\n"
      (let ((pos (string-match ":author:" (buffer-string))))
        ;; the attribute name is metadata, not part of the title
        (expect (asciidoc-test-face-at (+ 1 pos 1))
                :to-equal 'asciidoc-metadata-key-face)
        ;; the leading ":" delimiter is not title-faced
        (expect (asciidoc-test-face-at (1+ pos))
                :not :to-equal 'asciidoc-document-title-face)))))

;;; Font-lock: inline content inside titles

(describe "Font-lock: inline content inside titles"
  (it "keeps inline markup inside a section title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "== Using *bold* and `code`\n"
      (expect (asciidoc-test-faces-in "bold")
              :to-equal '(bold asciidoc-title-1-face))
      (expect (asciidoc-test-faces-in "code")
              :to-equal '(asciidoc-code-face asciidoc-title-1-face))))

  (it "keeps inline markup inside the document title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= The _big_ guide\n"
      (expect (asciidoc-test-faces-in "big")
              :to-equal '(italic asciidoc-document-title-face))))

  (it "keeps inline markup inside a block title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ".A _fancy_ title\n----\ncode\n----\n"
      (expect (asciidoc-test-faces-in "fancy")
              :to-equal '(italic font-lock-type-face))))

  (it "highlights an attribute reference inside an attribute value"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n:base: x\n:full: {base}/a\n\ntext\n"
      (expect (asciidoc-test-faces-in "{base}")
              :to-equal '(font-lock-variable-name-face
                          asciidoc-metadata-value-face))))

  (it "keeps inline markup inside a Markdown-style quote"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "> one\n> *bold* two\n"
      (expect (asciidoc-test-faces-in "bold")
              :to-equal '(bold font-lock-doc-face))))

  (it "does not let a title swallow markup at the start of the next line"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "== One\n*bold* para\n"
      (expect (asciidoc-test-faces-in "bold") :to-equal '(bold)))))

;;; Font-lock: after edits

;; Everything above fontifies a finished buffer.  These edit one that is
;; already fontified, which is what exercises the inline parser's ranges
;; being recomputed as the block structure changes.

(describe "Font-lock: after edits"
  (it "fontifies markup typed on a new line of a paragraph"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "First line\n"
      (goto-char (point-max))
      (insert "*bold* here\n")
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "bold") :to-equal '(bold))))

  (it "drops the face once a span loses its closing delimiter"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "Some *bold* text\n"
      (goto-char (point-min))
      (search-forward "bold*")
      (delete-char -1)
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "bold") :to-be nil)))

  (it "fontifies markup in a paragraph that becomes a list item"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "intro\n\nan `item` here\n"
      (goto-char (point-min))
      (search-forward "an ")
      (goto-char (match-beginning 0))
      (insert "* ")
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "item") :to-equal '(asciidoc-code-face))
      (expect (asciidoc-test-faces-in "* an") :to-equal '(asciidoc-markup-face))))

  (it "fontifies a paragraph that becomes a title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "A *bold* line\n"
      (goto-char (point-min))
      (insert "== ")
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "bold")
              :to-equal '(bold asciidoc-title-1-face))
      (expect (asciidoc-test-faces-in "line")
              :to-equal '(asciidoc-title-1-face))))

  (it "keeps later markup fontified when a block is inserted above it"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "intro\n\nSome *bold* text\n"
      (goto-char (point-min))
      (insert "* a\n* b\n\n----\n== x\n----\n\n")
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "bold") :to-equal '(bold))))

  (it "fontifies markup in a cell added to a table"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "|===\n|a |b\n\n|c |d\n|===\n"
      (goto-char (point-min))
      (search-forward "|d")
      (insert "\n|e|*bold*")
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "bold") :to-equal '(bold)))))

;;; Font-lock: comments

(describe "Font-lock: comments"
  (it "fontifies line comments"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "// a comment\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'font-lock-comment-face))))

;;; Font-lock: inline

(describe "Font-lock: inline"

  (it "fontifies bold text"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "some *bold* text\n"
      ;; The `*bold*' part should have the bold face.
      (let ((star-pos (string-match "\\*bold" "some *bold* text")))
        (expect (asciidoc-test-face-at (+ (point-min) star-pos))
                :to-equal 'bold))))

  (it "fontifies italic text"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "some _italic_ text\n"
      (let ((pos (string-match "_italic" "some _italic_ text")))
        (expect (asciidoc-test-face-at (+ (point-min) pos))
                :to-equal 'italic))))

  (it "fontifies monospace text"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "some `mono` text\n"
      (let ((pos (string-match "`mono" "some `mono` text")))
        (expect (asciidoc-test-face-at (+ (point-min) pos))
                :to-equal 'asciidoc-code-face))))

  (it "fades typographic-quote delimiters and leaves the text plain"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "say \"`hello`\" now\n"
      (let ((open (string-match "\"`" (buffer-string)))
            (text (string-match "hello" (buffer-string))))
        ;; both characters of the opener fade into the markup face
        (expect (asciidoc-test-face-at (1+ open)) :to-equal 'asciidoc-markup-face)
        (expect (asciidoc-test-face-at (+ 2 open)) :to-equal 'asciidoc-markup-face)
        ;; the quoted prose stays unfaced
        (expect (asciidoc-test-face-at (1+ text)) :to-be nil))))

  (it "fontifies single typographic quotes too"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "an '`aside`' here\n"
      (let ((open (string-match "'`" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ open))
                :to-equal 'asciidoc-markup-face))))

  (it "fontifies superscript text and raises it"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "E = mc^2^ today\n"
      (let ((pos (+ (point-min) (string-match "2" "E = mc^2^ today"))))
        (expect (asciidoc-test-face-at pos)
                :to-equal 'asciidoc-superscript-face)
        (expect (get-text-property pos 'display)
                :to-equal (list 'raise asciidoc-superscript-raise)))))

  (it "fontifies subscript text and lowers it"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "H~2~O is water\n"
      (let ((pos (+ (point-min) (string-match "2" "H~2~O is water"))))
        (expect (asciidoc-test-face-at pos)
                :to-equal 'asciidoc-subscript-face)
        (expect (get-text-property pos 'display)
                :to-equal (list 'raise asciidoc-subscript-raise)))))

  (it "leaves the superscript delimiters on the baseline"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "E = mc^2^ today\n"
      ;; the opening `^' must not carry the raise display property
      (let ((caret (+ (point-min) (string-match "\\^2" "E = mc^2^ today"))))
        (expect (get-text-property caret 'display) :to-be nil))))

  (it "fontifies autolinks with the URL face"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "Visit https://example.com for details.\n"
      (let ((pos (string-match "https" "Visit https://example.com for details.")))
        (expect (asciidoc-test-face-at (+ (point-min) pos))
                :to-equal 'asciidoc-url-face))))

  (it "fontifies a link label distinctly from its URL"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "See https://example.com[the docs] now.\n"
      (let ((url (string-match "example" (buffer-string)))
            (label (string-match "the docs" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) url))
                :to-equal 'asciidoc-url-face)
        (expect (asciidoc-test-face-at (+ (point-min) label))
                :to-equal 'asciidoc-link-face))))

  (it "leaves a URL inside a macro's attribute list as plain text"
    (asciidoc-test-assume-grammars)
    ;; The `link=' target of an `image:' macro should not be singled out as
    ;; a standalone URL, so it matches a `{attr}'-based target.
    (with-fontified-asciidoc-buffer
        "image:badge.svg[Badge,link=\"https://example.com/x\"]\n"
      (let ((pos (string-match "https" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-be nil)
        (expect (get-text-property (+ (point-min) pos) 'keymap) :to-be nil))))

  (it "fontifies footnote marker and text distinctly"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "Claim footnote:[a source] here.\n"
      (expect (asciidoc-test-face-at (+ (point-min) (string-match "footnote" (buffer-string))))
              :to-equal 'asciidoc-footnote-marker-face)
      (expect (asciidoc-test-face-at (+ (point-min) (string-match "a source" (buffer-string))))
              :to-equal 'asciidoc-footnote-text-face)))

  (it "fontifies cross-references with the cross-reference face"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\nSee <<some-id>> for details.\n"
      (let ((pos (string-match "<<some-id>>" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'asciidoc-cross-reference-face))))

  (it "fontifies anchors with the anchor face"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\n[[my-anchor]] target.\n"
      (let ((pos (string-match "\\[\\[my-anchor" (buffer-string))))
        (expect (asciidoc-test-face-at (+ pos 2))
                :to-equal 'asciidoc-anchor-face))))

  (it "gives reference faces their aligned looks"
    ;; cross-references read as links (navigable); anchors recede but stay
    ;; findable via an overline; footnote bodies recede into the comment face
    (expect (face-attribute 'asciidoc-cross-reference-face :inherit nil t)
            :to-equal 'link)
    (expect (face-attribute 'asciidoc-anchor-face :overline nil t) :to-be-truthy)
    (expect (face-attribute 'asciidoc-footnote-text-face :inherit nil t)
            :to-equal 'font-lock-comment-face))

  (it "fontifies a highlighted span with the highlight face"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "A #marked# word.\n"
      (let ((pos (string-match "marked" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'asciidoc-highlight-face))))

  (it "fontifies a role name and applies a known role's styling"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "A [.underline]#styled# word.\n"
      (let ((role (string-match "underline" (buffer-string)))
            (text (string-match "styled" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ role))
                :to-equal 'font-lock-preprocessor-face)
        ;; a known role (underline) styles the span text accordingly
        (expect (asciidoc-test-face-at (1+ text))
                :to-equal 'asciidoc-underline-face))))

  (it "leaves an unknown role's span unstyled"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "A [.bogus]#plain# word.\n"
      (let ((text (string-match "plain" (buffer-string))))
        ;; no styling face, and crucially not the highlight/mark face
        (expect (asciidoc-test-face-at (1+ text)) :to-equal 'default))))

  (it "fontifies multiple roles on an unconstrained span"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "A [.big.bold]##word## here.\n"
      (let ((big (string-match "big" (buffer-string)))
            (bold (string-match "bold" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ big))
                :to-equal 'font-lock-preprocessor-face)
        (expect (asciidoc-test-face-at (1+ bold))
                :to-equal 'font-lock-preprocessor-face)))))

;;; Font-lock: inline content inside blocks
;;
;; The inline parser is restricted to inline-content ranges via
;; `treesit-range-settings'.  These tests guard that inline markup is
;; still fontified inside the various containers, and that block markup
;; no longer poisons inline fontification later in the buffer.

(describe "Font-lock: inline content inside blocks"
  (it "fontifies markup at the start of a line that follows another line"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "First line\n*bold* here\n"
      (let ((pos (string-match "\\*bold" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-equal 'bold))))

  (it "fontifies a span that runs over two lines of a paragraph"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "Some *bold\ntext* here\n"
      (let ((pos (string-match "text\\*" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-equal 'bold))))

  (it "fontifies code inside an unordered list item"
    (asciidoc-test-assume-grammars)
    (expect (asciidoc-test-mono-face "* item with `code` here\n" "`code`")
            :to-equal 'asciidoc-code-face))

  (it "fontifies code inside a table cell"
    (asciidoc-test-assume-grammars)
    (expect (asciidoc-test-mono-face "|===\n| cell `code` text\n|===\n" "`code`")
            :to-equal 'asciidoc-code-face))

  (it "fontifies code inside a quote block"
    (asciidoc-test-assume-grammars)
    (expect (asciidoc-test-mono-face "____\nquoted `code` text\n____\n" "`code`")
            :to-equal 'asciidoc-code-face))

  (it "fontifies code after a stray list marker (no cascade)"
    (asciidoc-test-assume-grammars)
    ;; A `*' list marker with no matching `*' used to put the inline
    ;; parser into an error state spanning the rest of the buffer.
    (expect (asciidoc-test-mono-face
             "* a lone bullet\n\nlater paragraph with `code`.\n" "`code`")
            :to-equal 'asciidoc-code-face))

  (it "produces no inline parse error for a mixed document"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "= Title\n\n* one\n* two\n* three\n\nText `code` and more.\n"
      (let ((parser (car (treesit-parser-list nil 'asciidoc-inline))))
        (expect (string-match-p
                 "ERROR" (treesit-node-string (treesit-parser-root-node parser)))
                :to-be nil)))))

;;; Font-lock: blocks

(describe "Font-lock: blocks"
  (it "fontifies listing block body"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "----\nsome code\n----\n"
      (goto-char (point-min))
      (forward-line 1)
      (expect (asciidoc-test-face-at (point))
              :to-equal 'asciidoc-code-face)))

  (it "fontifies indented literal blocks"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\n  indented literal\n"
      (goto-char (point-min))
      (forward-line 2)
      (expect (asciidoc-test-face-at (point))
              :to-equal 'font-lock-string-face)))

  (it "fontifies markdown-style quote blocks"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\n> A quoted line\n"
      (goto-char (point-min))
      (forward-line 2)
      (expect (asciidoc-test-face-at (point))
              :to-equal 'font-lock-doc-face)))

  (it "fontifies thematic breaks"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\n'''\n"
      (goto-char (point-min))
      (forward-line 2)
      (expect (asciidoc-test-face-at (point))
              :to-equal 'font-lock-comment-delimiter-face))))

;;; Font-lock: block delimiters

(describe "Font-lock: block delimiters"
  (it "fontifies listing block delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "----\ncode\n----\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face)))

  (it "fontifies literal block delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "....\nlit\n....\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face)))

  (it "fontifies passthrough block delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "++++\npass\n++++\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face)))

  (it "fontifies open block delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "--\nopen\n--\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face)))

  (it "fontifies quote block delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "____\nquote\n____\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face)))

  (it "fontifies example block delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "====\nexample\n====\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face))))

;;; Font-lock: list markers

(describe "Font-lock: list markers"
  (it "fades unordered and ordered markers into the markup face"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "* one\n"
      (expect (asciidoc-test-face-at (point-min)) :to-equal 'asciidoc-markup-face))
    (with-fontified-asciidoc-buffer ". one\n"
      (expect (asciidoc-test-face-at (point-min)) :to-equal 'asciidoc-markup-face)))

  (it "keeps the checkbox distinct while fading its bullet"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "* [x] done\n"
      ;; the `*' bullet fades, but the `[x]' checkbox stays a meaningful token
      (expect (asciidoc-test-face-at (point-min)) :to-equal 'asciidoc-markup-face)
      (let ((box (string-match "\\[x\\]" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ box))
                :to-equal 'font-lock-constant-face)))))

;;; Font-lock: tables

(describe "Font-lock: tables"
  (it "fontifies table delimiters"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "|===\n| A | B\n|===\n"
      (expect (asciidoc-test-face-at 1)
              :to-equal 'asciidoc-markup-face)))

  (it "fontifies table cell format specifiers"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "|===\na| x\n|===\n"
      ;; The "a" cell-format spec on line 2 should get preprocessor face.
      (let ((pos (string-match "a| x" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'font-lock-preprocessor-face))))

  (it "fontifies the CSV table fence"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ",===\nName,Age\n,===\n"
      (expect (asciidoc-test-face-at 1) :to-equal 'asciidoc-markup-face)))

  (it "fontifies the DSV table fence"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ":===\na:b:c\n:===\n"
      (expect (asciidoc-test-face-at 1) :to-equal 'asciidoc-markup-face)))

  (it "fontifies inline markup in a cell that directly follows another"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "|===\n|foo|*bold*\n|===\n"
      (let ((pos (string-match "\\*bold" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-equal 'bold))))

  (it "fontifies inline markup inside a CSV cell"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ",===\nName,*bold*\n,===\n"
      (let ((pos (string-match "\\*bold" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-equal 'bold))))

  (it "fontifies inline markup inside a DSV cell"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ":===\nTerm:_def_\n:===\n"
      (let ((pos (string-match "_def" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-equal 'italic))))

  (it "fontifies the header row"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "|===\n|Name |*Note*\n\n|foo |bar\n|===\n"
      (expect (asciidoc-test-faces-in "Name")
              :to-equal '(asciidoc-table-header-face))
      (expect (asciidoc-test-faces-in "Note")
              :to-equal '(bold asciidoc-table-header-face))
      (expect (asciidoc-test-faces-in "foo") :to-be nil)))

  (it "fontifies a header row set by the header option"
    (asciidoc-test-assume-grammars)
    (dolist (attrs '("[%header]" "[options=\"header\"]"))
      (with-fontified-asciidoc-buffer
          (concat attrs "\n|===\n|Name |Note\n|foo |bar\n|===\n")
        (expect (asciidoc-test-faces-in "Name")
                :to-equal '(asciidoc-table-header-face))
        (expect (asciidoc-test-faces-in "foo") :to-be nil)))))

;;; Font-lock: description lists

(describe "Font-lock: description lists"
  (it "fontifies the term and the `::' marker distinctly"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "CPU:: The brain.\n"
      (expect (asciidoc-test-face-at (point-min))
              :to-equal 'font-lock-keyword-face)
      (let ((marker (string-match "::" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ marker))
                :to-equal 'asciidoc-markup-face))))

  (it "fontifies inline markup inside a description definition"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "CPU:: The *brain* of it.\n"
      (let ((pos (string-match "\\*brain" (buffer-string))))
        (expect (asciidoc-test-face-at (+ (point-min) pos)) :to-equal 'bold)))))

;;; Font-lock: attributes

(describe "Font-lock: attributes"
  (it "fontifies document attribute name"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ":author: Someone\n"
      ;; "author" should get the metadata-key face
      (expect (asciidoc-test-face-at 2)
              :to-equal 'asciidoc-metadata-key-face)))

  (it "fontifies document attribute value"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer ":author: Jane Doe\n"
      (let ((pos (string-match "Jane" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'asciidoc-metadata-value-face))))

  (it "highlights inline attribute references"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\nSee {version} now.\n"
      (let ((pos (string-match "{version}" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'font-lock-variable-name-face))))

  (it "distinguishes intrinsic attributes from user references"
    (asciidoc-test-assume-grammars)
    ;; `{cpp}' is a built-in intrinsic, faced separately from a user `{name}'
    (with-fontified-asciidoc-buffer "= T\n\nUse {cpp} here.\n"
      (let ((pos (string-match "{cpp}" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'font-lock-escape-face))))

  (it "does not treat a brace group inside inline code as a reference"
    (asciidoc-test-assume-grammars)
    ;; `{x}' inside `code` stays monospace; the inline parser doesn't
    ;; re-parse a reference there, so shell-like `${x}' is left alone
    (with-fontified-asciidoc-buffer "= T\n\nRun `${x}` now.\n"
      (let ((pos (string-match "{x}" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'asciidoc-code-face)))))

;;; Font-lock: admonitions

(describe "Font-lock: admonitions"
  (it "color-codes the NOTE label"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= Title\n\nNOTE: This is a note.\n"
      (let ((pos (string-match "NOTE:" (buffer-string))))
        ;; the keyword and its trailing colon both get the label face
        (expect (asciidoc-test-face-at-includes
                 (1+ pos) 'asciidoc-admonition-note-label-face)
                :to-be-truthy)
        (expect (asciidoc-test-face-at-includes
                 (+ 1 pos 4) 'asciidoc-admonition-note-label-face)
                :to-be-truthy))))

  (it "tints the whole admonition body, including continuation lines"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "= Title\n\nWARNING: first line\nsecond line\n\nplain paragraph.\n"
      (let ((cont (string-match "second line" (buffer-string)))
            (plain (string-match "plain paragraph" (buffer-string))))
        ;; the continuation line carries the block background
        (expect (asciidoc-test-face-at-includes
                 (1+ cont) 'asciidoc-admonition-warning-face)
                :to-be-truthy)
        ;; the following plain paragraph does not
        (expect (asciidoc-test-face-at-includes
                 (1+ plain) 'asciidoc-admonition-warning-face)
                :to-be nil))))

  (it "does not clobber inline markup in the admonition body"
    (asciidoc-test-assume-grammars)
    ;; Inline `code` keeps its monospace face; the block background is
    ;; layered underneath, not in place of it.
    (with-fontified-asciidoc-buffer "= Title\n\nNOTE: see `code` here.\n"
      (let ((pos (string-match "`code`" (buffer-string))))
        (expect (asciidoc-test-face-at-includes (1+ pos) 'asciidoc-code-face)
                :to-be-truthy))))

  (it "does not treat a NOTE: line inside a listing block as an admonition"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\n----\nNOTE: just code\n----\n"
      (let ((pos (string-match "NOTE:" (buffer-string))))
        (expect (asciidoc-test-face-at-includes
                 (1+ pos) 'asciidoc-admonition-note-label-face)
                :to-be nil))))

  (it "leaves the body untinted when block fontification is off"
    (asciidoc-test-assume-grammars)
    (let ((asciidoc-fontify-admonition-blocks nil))
      (with-fontified-asciidoc-buffer "= Title\n\nNOTE: a note.\n"
        (let ((pos (string-match "a note" (buffer-string))))
          ;; label still color-coded, but no background on the body
          (expect (asciidoc-test-face-at-includes
                   (1+ pos) 'asciidoc-admonition-note-face)
                  :to-be nil)))))

  (it "recognizes all admonition labels with per-type faces"
    (asciidoc-test-assume-grammars)
    (dolist (label '("NOTE" "TIP" "IMPORTANT" "CAUTION" "WARNING"))
      (with-fontified-asciidoc-buffer (format "= Title\n\n%s: body.\n" label)
        (let ((pos (string-match label (buffer-string)))
              (face (intern (format "asciidoc-admonition-%s-label-face"
                                    (downcase label)))))
          (expect (asciidoc-test-face-at-includes (1+ pos) face)
                  :to-be-truthy))))))

;;; Native source block fontification

(describe "Block attribute extraction"
  (it "preserves attribute text without brackets or the trailing newline"
    (asciidoc-test-assume-grammars)
    (dolist (value '("source,emacs-lisp" ",emacs-lisp"
                     "source%nowrap,python" "source,ruby,subs=\"verbatim,quotes\""))
      (with-asciidoc-buffer (format "[%s]\n----\ncode\n----\n" value)
        (let ((attr (cdar (treesit-query-capture
                          (treesit-buffer-root-node 'asciidoc)
                          '((element_attr) @attr)))))
          (expect attr :not :to-be nil)
          (expect (asciidoc--element-attr-value attr) :to-equal value))))))

(describe "Source block language extraction"
  (it "extracts the language from a source block attribute list"
    (expect (asciidoc--code-block-language "source,ruby") :to-equal "ruby"))
  (it "handles an empty leading style"
    (expect (asciidoc--code-block-language ",js") :to-equal "js"))
  (it "ignores positional style options"
    (expect (asciidoc--code-block-language "source%nowrap,python")
            :to-equal "python"))
  (it "returns nil for non-source styles"
    (expect (asciidoc--code-block-language "NOTE") :to-be nil)
    (expect (asciidoc--code-block-language "quote") :to-be nil))
  (it "returns nil when there is no language"
    (expect (asciidoc--code-block-language "source") :to-be nil)))

(describe "Source block language mode resolution"
  (it "resolves a single mapped mode"
    (let ((asciidoc-code-lang-modes '(("foo" . emacs-lisp-mode))))
      (expect (asciidoc--code-block-lang-mode "foo") :to-equal 'emacs-lisp-mode)))
  (it "resolves a candidate list to the first available mode"
    (let ((asciidoc-code-lang-modes
           '(("foo" . (asciidoc-no-such-mode emacs-lisp-mode)))))
      (expect (asciidoc--code-block-lang-mode "foo") :to-equal 'emacs-lisp-mode)))
  (it "falls back to LANG-mode when not in the alist"
    (let ((asciidoc-code-lang-modes nil))
      (expect (asciidoc--code-block-lang-mode "emacs-lisp")
              :to-equal 'emacs-lisp-mode)))
  (it "resolves json to an available json mode"
    (expect (memq (asciidoc--code-block-lang-mode "json")
                  '(js-json-mode json-ts-mode json-mode))
            :to-be-truthy))
  (it "returns nil when no candidate is available"
    (let ((asciidoc-code-lang-modes '(("foo" . (asciidoc-no-such-mode)))))
      (expect (asciidoc--code-block-lang-mode "foo") :to-be nil))))

(describe "Native source block fontification"
  (it "fontifies a source block with the language major mode"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "= T\n\n[source,emacs-lisp]\n----\n(defun foo () nil)\n----\n"
      (let ((pos (string-match "defun" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'font-lock-keyword-face))))

  (it "leaves the code face when fontification is disabled"
    (asciidoc-test-assume-grammars)
    (let ((asciidoc-fontify-code-blocks-natively nil))
      (with-fontified-asciidoc-buffer
          "= T\n\n[source,emacs-lisp]\n----\n(defun foo () nil)\n----\n"
        (let ((pos (string-match "defun" (buffer-string))))
          (expect (asciidoc-test-face-at (1+ pos))
                  :to-equal 'asciidoc-code-face)))))

  (it "respects the size cap"
    (asciidoc-test-assume-grammars)
    (let ((asciidoc-fontify-code-blocks-natively 3))
      (with-fontified-asciidoc-buffer
          "= T\n\n[source,emacs-lisp]\n----\n(defun foo () nil)\n----\n"
        (let ((pos (string-match "defun" (buffer-string))))
          (expect (asciidoc-test-face-at (1+ pos))
                  :to-equal 'asciidoc-code-face)))))

  (it "does not natively fontify a plain listing block"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= T\n\n----\n(defun foo () nil)\n----\n"
      (let ((pos (string-match "defun" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'asciidoc-code-face))))

  (it "keeps the code face for an unknown language"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "= T\n\n[source,nosuchlang]\n----\nplain text\n----\n"
      (let ((pos (string-match "plain" (buffer-string))))
        (expect (asciidoc-test-face-at (1+ pos))
                :to-equal 'asciidoc-code-face))))

  (it "does not recurse on a [source,asciidoc] block"
    (asciidoc-test-assume-grammars)
    ;; Resolving the language to `asciidoc-mode' itself must not re-enter
    ;; native fontification; the body keeps the verbatim code face.
    (with-fontified-asciidoc-buffer
        "= T\n\n[source,asciidoc]\n----\n== Nested\n----\n"
      (let ((pos (string-match "Nested" (buffer-string))))
        (expect (asciidoc-test-face-at pos)
                :to-equal 'asciidoc-code-face)))))

;;; Outline

(describe "Outline"
  (it "cycles from top-level sections to all headings to the full document"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "= Doc\n\n== One\n\n=== Sub\n\nBody\n\n== Two\n"
      (cl-flet ((visible-p (text)
                  (save-excursion
                    (goto-char (point-min))
                    (search-forward text)
                    (not (invisible-p (match-beginning 0))))))
        (outline-cycle-buffer)
        (expect (visible-p "Doc") :to-be-truthy)
        (expect (visible-p "One") :to-be-truthy)
        (expect (visible-p "Sub") :to-be nil)
        (expect (visible-p "Two") :to-be-truthy)
        (outline-cycle-buffer)
        (expect (visible-p "Sub") :to-be-truthy)
        (expect (visible-p "Body") :to-be nil)
        (outline-cycle-buffer)
        (expect (visible-p "Body") :to-be-truthy))))

  (it "visits the previous subsection and its parent"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== One\n\n=== Sub\n\n==== Detail\n\n== Two\n"
      (search-forward "Two")
      (beginning-of-line)
      (outline-previous-heading)
      (expect (looking-at "==== Detail") :to-be-truthy)
      (outline-up-heading 1)
      (expect (looking-at "=== Sub") :to-be-truthy))))

;;; Imenu

(describe "Imenu"
  (it "lists sections by title, nested like the document"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "= Doc\n\n== First\n\n=== Second\n\ntext\n\n== Third\n"
      (let ((sections (cdr (assoc "Section" (treesit-simple-imenu)))))
        (expect (mapcar #'car sections) :to-equal '("Doc" "First" "Third"))
        ;; A section with subsections is a submenu: an entry for the
        ;; section itself, then its children.
        (expect (mapcar #'car (cdr (assoc "First" sections)))
                :to-equal '(" " "Second")))))

  (it "leaves out heading-like lines inside a listing block"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== Real\n\n----\n== Not a heading\n----\n"
      (expect (mapcar #'car (cdr (assoc "Section" (treesit-simple-imenu))))
              :to-equal '("Real")))))

;;; Sections

(describe "Sections"
  (it "reports the path of section titles around point"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "= Doc\n\nintro\n\n== One\n\n=== Sub\n\ntext\n\n== Two\n"
      (search-forward "text")
      (expect (add-log-current-defun) :to-equal "One.Sub")
      (goto-char (point-min))
      (search-forward "intro")
      (expect (add-log-current-defun) :to-be nil)))

  (it "leaves earlier sibling sections out of the path"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== One\n\n=== SubA\n\nx\n\n=== SubB\n\nyyy\n\n== Two\n\nzzz\n"
      (search-forward "yyy")
      (expect (add-log-current-defun) :to-equal "One.SubB")
      (search-forward "zzz")
      (expect (add-log-current-defun) :to-equal "Two")))

  (it "attributes the blank lines after a section to that section"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== One\n\nbody\n\n\n\n== Two\n\nmore\n"
      (search-forward "body\n\n")
      (expect (add-log-current-defun) :to-equal "One")
      (asciidoc-narrow-to-section)
      (expect (buffer-string) :to-equal "== One\n\nbody\n")))

  (it "highlights and indexes a document that starts below level 1"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "=== Sub\n\nSome *bold* text.\n\n==== Deeper\n\nMore.\n"
      (expect (asciidoc-test-faces-in "Sub")
              :to-equal '(asciidoc-title-2-face))
      (expect (asciidoc-test-faces-in "bold") :to-equal '(bold))
      (let ((index (cdr (assoc "Section" (treesit-simple-imenu)))))
        (expect (caar index) :to-equal "Sub")
        (expect (assoc "Deeper" (cdar index)) :to-be-truthy))))

  (it "keeps highlighting while narrowed to a subsection"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== One\n\nbody\n\n=== Sub\n\ntext\n\n== Two\n\nmore\n"
      (search-forward "text")
      (asciidoc-narrow-to-section)
      (expect (buffer-string) :to-equal "=== Sub\n\ntext\n")
      (goto-char (point-max))
      (insert "\nNew *bold* words.\n")
      (font-lock-ensure)
      (expect (asciidoc-test-faces-in "bold") :to-equal '(bold))
      (expect (asciidoc-test-faces-in "Sub")
              :to-equal '(asciidoc-title-2-face))))

  (it "narrows to the section around point, subsections included"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== One\n\nbody\n\n=== Sub\n\ntext\n\n== Two\n\nmore\n"
      (search-forward "body")
      (asciidoc-narrow-to-section)
      (expect (buffer-string) :to-equal "== One\n\nbody\n\n=== Sub\n\ntext\n")
      (widen)
      (search-forward "text")
      (asciidoc-narrow-to-section)
      (expect (buffer-string) :to-equal "=== Sub\n\ntext\n")))

  (it "refuses to narrow outside of any section"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "Just a paragraph.\n"
      (expect (asciidoc-narrow-to-section) :to-throw 'user-error)))

  (it "remaps narrow-to-defun to the section command"
    (expect (keymap-lookup asciidoc-mode-map "<remap> <narrow-to-defun>")
            :to-be #'asciidoc-narrow-to-section)))

;;; Navigation

(describe "Navigation"
  (it "moves to next section with beginning-of-defun"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== First\n\nSome text.\n\n== Second\n"
      (goto-char (point-min))
      (beginning-of-defun -1)
      (expect (looking-at "== Second") :to-be-truthy)))

  (it "moves to previous section with beginning-of-defun"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== First\n\nSome text.\n\n== Second\n"
      (goto-char (point-max))
      (beginning-of-defun)
      (expect (looking-at "== Second") :to-be-truthy)))

  (it "moves forward by sentence across paragraphs"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== S\n\nFirst paragraph.\n\nSecond paragraph.\n"
      (goto-char (point-min))
      (search-forward "First")
      (goto-char (match-beginning 0))
      (forward-sentence)
      (expect (looking-at "\nSecond") :to-be-truthy))))

;;; Reference navigation

(describe "Reference navigation"
  (it "jumps from a cross-reference to its anchor"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[[target]] The target.\n\nSee <<target>> now.\n"
      (re-search-forward "<<t")
      (backward-char)
      (asciidoc-follow-reference-at-point)
      (expect (looking-at "\\[\\[target\\]\\]") :to-be-truthy)))

  (it "jumps from an xref macro to a shorthand anchor"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[#sec] Section.\n\nSee xref:sec[the section].\n"
      (re-search-forward "xref:s")
      (backward-char)
      (asciidoc-follow-reference-at-point)
      (expect (looking-at "\\[#sec\\]") :to-be-truthy)))

  (it "pushes the mark before jumping"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[[target]] here.\n\nSee <<target>>.\n"
      (re-search-forward "<<t")
      (backward-char)
      (let ((from (point)))
        (asciidoc-follow-reference-at-point)
        (expect (mark) :to-equal from))))

  (it "opens a bare URL with browse-url"
    (asciidoc-test-assume-grammars)
    (let (followed)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq followed url))))
        (with-fontified-asciidoc-buffer "Visit https://example.com today.\n"
          (re-search-forward "https")
          (backward-char)
          (asciidoc-follow-reference-at-point)
          (expect followed :to-equal "https://example.com")))))

  (it "opens a link macro target with browse-url"
    (asciidoc-test-assume-grammars)
    (let (followed)
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq followed url))))
        (with-fontified-asciidoc-buffer "See link:https://example.com[the site].\n"
          (re-search-forward "link:h")
          (backward-char)
          (asciidoc-follow-reference-at-point)
          (expect followed :to-equal "https://example.com")))))

  (it "follows a cross-reference to a section by its auto-id"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "= D\n\n== Getting Started\n\nSee <<_getting_started>>.\n"
      (re-search-forward "<<_")
      (backward-char)
      (asciidoc-follow-reference-at-point)
      (expect (looking-at "== Getting Started") :to-be-truthy)))

  (it "follows a natural-title cross-reference to its section"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "== Getting Started\n\nSee <<Getting Started>>.\n"
      (re-search-forward "<<G")
      (backward-char)
      (asciidoc-follow-reference-at-point)
      (expect (looking-at "== Getting Started") :to-be-truthy)))

  (it "errors when a cross-reference has no anchor"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "See <<missing>> here.\n"
      (re-search-forward "<<m")
      (backward-char)
      (expect (asciidoc-follow-reference-at-point) :to-throw 'user-error)))

  (it "marks reference text as clickable"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[[target]] x\n\nSee <<target>> now.\n"
      (let ((pos (+ (point-min) (string-match "<<target" (buffer-string)))))
        (expect (get-text-property pos 'keymap)
                :to-equal asciidoc-reference-map))))

  (it "underlines reference text under the mouse pointer"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[[target]] x\n\nSee <<target>> now.\n"
      (let ((pos (+ (point-min) (string-match "<<target" (buffer-string)))))
        (expect (get-text-property pos 'mouse-face)
                :to-equal 'asciidoc-link-mouse-face)
        (expect (face-attribute 'asciidoc-link-mouse-face :underline nil t)
                :to-be-truthy)))))

;;; Section id generation

(describe "Section id generation"
  (it "matches Asciidoctor's default algorithm"
    (with-temp-buffer
      (expect (asciidoc--section-id "Introduction to AsciiDoc")
              :to-equal "_introduction_to_asciidoc")
      (expect (asciidoc--section-id "What's New?") :to-equal "_what_s_new")
      (expect (asciidoc--section-id "Section 1.2") :to-equal "_section_1_2")))

  (it "honors a custom idseparator"
    (with-temp-buffer
      (insert ":idseparator: -\n")
      (expect (asciidoc--section-id "Hello World") :to-equal "_hello-world")))

  (it "honors a custom idprefix"
    (with-temp-buffer
      (insert ":idprefix: sect_\n")
      (expect (asciidoc--section-id "Goals") :to-equal "sect_goals"))))

;;; Xref backend

(describe "Xref backend"
  (it "reports the cross-reference id at point"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "See <<my-id>> now.\n"
      (re-search-forward "<<m")
      (backward-char)
      (expect (xref-backend-identifier-at-point 'asciidoc) :to-equal "my-id")))

  (it "reports the id of an xref macro at point"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "See xref:my-id[text].\n"
      (re-search-forward "xref:m")
      (backward-char)
      (expect (xref-backend-identifier-at-point 'asciidoc) :to-equal "my-id")))

  (it "resolves a definition to its explicit anchor"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[[my-id]] here.\n\nSee <<my-id>>.\n"
      (let* ((defs (xref-backend-definitions 'asciidoc "my-id"))
             (loc (xref-item-location (car defs))))
        (expect (length defs) :to-equal 1)
        (goto-char (marker-position (xref-location-marker loc)))
        (expect (looking-at "\\[\\[my-id\\]\\]") :to-be-truthy))))

  (it "resolves a definition to a section by auto-id"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "= D\n\n== Getting Started\n\nSee <<_getting_started>>.\n"
      (let* ((defs (xref-backend-definitions 'asciidoc "_getting_started"))
             (loc (xref-item-location (car defs))))
        (goto-char (marker-position (xref-location-marker loc)))
        (expect (looking-at "== Getting Started") :to-be-truthy))))

  (it "resolves a definition by section title"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "== Getting Started\n\nSee <<Getting Started>>.\n"
      (let* ((defs (xref-backend-definitions 'asciidoc "Getting Started"))
             (loc (xref-item-location (car defs))))
        (goto-char (marker-position (xref-location-marker loc)))
        (expect (looking-at "== Getting Started") :to-be-truthy))))

  (it "offers explicit and section ids for completion"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "= D\n\n== Intro\n\n[[boom]] x\n"
      (let ((ids (xref-backend-identifier-completion-table 'asciidoc)))
        (expect (member "boom" ids) :to-be-truthy)
        (expect (member "_intro" ids) :to-be-truthy))))

  (it "does not offer a heading-like line inside a listing block"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "== Real\n\n----\n== Not a heading\n----\n"
      (expect (asciidoc--all-anchor-ids) :to-equal '("_real" "Real"))
      (expect (asciidoc--anchor-position "_not_a_heading") :to-be nil)))

  (it "finds <<id>> and xref:id[] references to an anchor"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer
        "[[foo]] def.\n\nSee <<foo>>, xref:foo[here], and <<foo,cap>>.\n"
      (expect (length (xref-backend-references 'asciidoc "foo")) :to-equal 3)))

  (it "reports the anchor id at point on a definition"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "[[my-anchor]] here.\n"
      (goto-char (point-min))
      (search-forward "my-anchor")
      (backward-char)
      (expect (xref-backend-identifier-at-point 'asciidoc)
              :to-equal "my-anchor"))))

;;; Cross-reference completion

(describe "Cross-reference completion"
  (it "completes ids and titles inside `<<'"
    (with-temp-buffer
      (insert "== My Section\n\n[[explicit]] x\n\nSee <<")
      (goto-char (point-max))
      (let* ((cap (asciidoc--capf))
             (cands (all-completions "" (nth 2 cap))))
        (expect (member "explicit" cands) :to-be-truthy)
        (expect (member "_my_section" cands) :to-be-truthy)
        (expect (member "My Section" cands) :to-be-truthy))))

  (it "completes ids inside `xref:'"
    (with-temp-buffer
      (insert "[[explicit]] x\n\nSee xref:")
      (goto-char (point-max))
      (let* ((cap (asciidoc--capf))
             (cands (all-completions "" (nth 2 cap))))
        (expect (member "explicit" cands) :to-be-truthy))))

  (it "bounds completion to the id text after `<<'"
    (with-temp-buffer
      (insert "See <<my-i")
      (goto-char (point-max))
      (let ((cap (asciidoc--capf)))
        (expect (buffer-substring-no-properties (nth 0 cap) (nth 1 cap))
                :to-equal "my-i"))))

  (it "completes attribute names inside `{'"
    (with-temp-buffer
      (insert ":custom-attr: v\n\nSee {cu")
      (goto-char (point-max))
      (let* ((cap (asciidoc--capf))
             (cands (all-completions "" (nth 2 cap))))
        (expect (member "custom-attr" cands) :to-be-truthy)
        (expect (member "doctitle" cands) :to-be-truthy))))

  (it "completes the language after `[source,'"
    (with-temp-buffer
      (insert "[source,ru")
      (goto-char (point-max))
      (let* ((cap (asciidoc--capf))
             (cands (all-completions "" (nth 2 cap))))
        (expect (member "ruby" cands) :to-be-truthy))))

  (it "does not complete in the reftext after a comma"
    (with-temp-buffer
      (insert "See <<id,the te")
      (goto-char (point-max))
      (expect (asciidoc--capf) :to-be nil)))

  (it "does not complete outside a cross reference"
    (with-temp-buffer
      (insert "just some text here")
      (goto-char (point-max))
      (expect (asciidoc--capf) :to-be nil)))

  (it "does not complete after the reference is closed"
    (with-temp-buffer
      (insert "See <<id>> and ")
      (goto-char (point-max))
      (expect (asciidoc--capf) :to-be nil))))

;;; Cross-file references

(describe "Cross-file references (Antora)"
  :var (root pages)
  (before-each
    (setq root (make-temp-file "asciidoc-antora" t))
    (setq pages (expand-file-name "modules/ROOT/pages" root))
    (make-directory (expand-file-name "basics" pages) t)
    (with-temp-file (expand-file-name "antora.yml" root)
      (insert "name: cider\nversion: ~\n"))
    (with-temp-file (expand-file-name "basics/install.adoc" pages)
      (insert "= Install\n\n== Setup Steps\n\ncontent\n"))
    (with-temp-file (expand-file-name "usage.adoc" pages)
      (insert "= Usage\n\nSee xref:basics/install.adoc#setup-steps[here].\n")))
  (after-each
    (dolist (b (buffer-list))
      (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
        (kill-buffer b)))
    (delete-directory root t))

  (it "detects the Antora context"
    (with-current-buffer (find-file-noselect (expand-file-name "usage.adoc" pages))
      (let ((ctx (asciidoc--antora-context)))
        (expect (plist-get ctx :module) :to-equal "ROOT")
        (expect (plist-get ctx :component) :to-equal "cider"))))

  (it "resolves a page fragment using Antora id rules"
    (with-current-buffer (find-file-noselect (expand-file-name "usage.adoc" pages))
      (let ((m (asciidoc--resolve-reference "basics/install.adoc#setup-steps")))
        (expect (file-name-nondirectory (buffer-file-name (marker-buffer m)))
                :to-equal "install.adoc")
        (with-current-buffer (marker-buffer m)
          (goto-char m)
          (expect (looking-at "== Setup Steps") :to-be-truthy)))))

  (it "resolves a bare page to the top of the file"
    (with-current-buffer (find-file-noselect (expand-file-name "usage.adoc" pages))
      (let ((m (asciidoc--resolve-reference "basics/install.adoc")))
        (expect (marker-position m) :to-equal 1)
        (expect (file-name-nondirectory (buffer-file-name (marker-buffer m)))
                :to-equal "install.adoc"))))

  (it "returns nil for a missing target file"
    (with-current-buffer (find-file-noselect (expand-file-name "usage.adoc" pages))
      (expect (asciidoc--resolve-reference "basics/nope.adoc#x") :to-be nil)))

  (it "opens the target file when following a cross-file xref"
    (asciidoc-test-assume-grammars)
    (with-current-buffer (find-file-noselect (expand-file-name "usage.adoc" pages))
      (font-lock-ensure)
      (goto-char (point-min))
      (re-search-forward "install.adoc#s")
      (backward-char)
      (asciidoc-follow-reference-at-point)
      (expect (get-file-buffer (expand-file-name "basics/install.adoc" pages))
              :to-be-truthy))))

(describe "Cross-file references (generic)"
  (it "resolves a relative path against the current file's directory"
    (let ((root (make-temp-file "asciidoc-generic" t)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name "sub" root))
            (with-temp-file (expand-file-name "sub/target.adoc" root)
              (insert "= Target\n\n[[anchor]] here.\n"))
            (with-temp-file (expand-file-name "main.adoc" root)
              (insert "= Main\n\nSee it.\n"))
            (with-current-buffer (find-file-noselect (expand-file-name "main.adoc" root))
              (let ((m (asciidoc--resolve-reference "sub/target.adoc#anchor")))
                (expect (file-name-nondirectory (buffer-file-name (marker-buffer m)))
                        :to-equal "target.adoc")
                (with-current-buffer (marker-buffer m)
                  (goto-char m)
                  (expect (looking-at "\\[\\[anchor\\]\\]") :to-be-truthy)))))
        (dolist (b (buffer-list))
          (when (and (buffer-file-name b) (string-prefix-p root (buffer-file-name b)))
            (kill-buffer b)))
        (delete-directory root t)))))

;;; Flyspell

(describe "Flyspell integration"

  (it "registers a flyspell verify predicate"
    (expect (get 'asciidoc-mode 'flyspell-mode-predicate)
            :to-equal 'asciidoc--flyspell-verify))

  (it "checks words in ordinary prose"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "Some ordinary prose here.\n"
      (goto-char (point-min))
      (search-forward "prose")
      (expect (asciidoc--flyspell-verify) :to-be-truthy)))

  (it "skips words inside a link"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "See https://zzqqzz.example here.\n"
      (goto-char (point-min))
      (search-forward "zzqqzz")
      (expect (asciidoc--flyspell-verify) :to-be nil)))

  (it "skips words inside a cross-reference"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "See <<some-section>> now.\n"
      (goto-char (point-min))
      (search-forward "section")
      (expect (asciidoc--flyspell-verify) :to-be nil)))

  (it "skips words inside inline code"
    (asciidoc-test-assume-grammars)
    (with-fontified-asciidoc-buffer "Run `somefn` to start.\n"
      (goto-char (point-min))
      (search-forward "somefn")
      (expect (asciidoc--flyspell-verify) :to-be nil))))

;;; Flymake

(describe "Flymake (Asciidoctor)"
  (it "parses per-line diagnostics into typed reports"
    (with-temp-buffer
      (insert "line one\nline two\nline three\n")
      (let ((diags (asciidoc--flymake-parse-output
                    (concat "asciidoctor: WARNING: <stdin>: line 2: invalid reference\n"
                            "asciidoctor: ERROR: <stdin>: Line 3: missing include\n")
                    (current-buffer) 0)))
        (expect (length diags) :to-equal 2)
        (expect (flymake-diagnostic-type (nth 0 diags)) :to-equal :warning)
        (expect (flymake-diagnostic-type (nth 1 diags)) :to-equal :error))))

  (it "surfaces a fatal failure with no locatable line as a buffer error"
    (with-temp-buffer
      (insert "= T\n\nbody\n")
      (let ((diags (asciidoc--flymake-parse-output
                    "asciidoctor: FAILED: missing converter for backend\n"
                    (current-buffer) 1)))
        (expect (length diags) :to-equal 1)
        (expect (flymake-diagnostic-type (car diags)) :to-equal :error))))

  (it "ignores unrelated output"
    (with-temp-buffer
      (insert "body\n")
      (expect (asciidoc--flymake-parse-output "all good\n" (current-buffer) 0)
              :to-be nil)))

  (it "registers the backend in asciidoc-mode buffers"
    (with-temp-buffer
      (asciidoc-mode)
      (expect (memq #'asciidoc-flymake flymake-diagnostic-functions)
              :to-be-truthy)))

  (it "reports an include error end to end"
    (assume (executable-find asciidoc-asciidoctor-command)
            "asciidoctor not installed")
    (let ((buf (generate-new-buffer "fm-test.adoc")) result done)
      (unwind-protect
          (with-current-buffer buf
            (setq buffer-file-name
                  (expand-file-name "fm-test.adoc" temporary-file-directory))
            (asciidoc-mode)
            (insert "= T\n\ninclude::no-such-file-xyz.adoc[]\n")
            (asciidoc-flymake (lambda (diags &rest _) (setq result diags done t)))
            (let ((n 0))
              (while (and (not done) (< n 100))
                (accept-process-output nil 0.1)
                (setq n (1+ n))))
            (expect done :to-be-truthy)
            (expect (> (length result) 0) :to-be-truthy))
        (when (buffer-live-p buf) (kill-buffer buf))))))

;;; Preview

(defun asciidoc-test-wait-for (predicate)
  "Wait up to ten seconds for PREDICATE to return non-nil."
  (let ((n 0))
    (while (and (not (funcall predicate)) (< n 100))
      (accept-process-output nil 0.1)
      (setq n (1+ n)))))

(defmacro asciidoc-test-with-file-buffer (content &rest body)
  "Run BODY in a buffer holding CONTENT that visits a file in a fresh directory.
The directory is bound to `dir' in BODY and removed afterwards."
  (declare (indent 1) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "asciidoc-test" t)))
          (buf (generate-new-buffer "preview-test.adoc")))
     (unwind-protect
         (with-current-buffer buf
           (setq buffer-file-name (expand-file-name "preview-test.adoc" dir)
                 default-directory dir)
           (insert ,content)
           (set-buffer-modified-p nil)
           ,@body)
       (when (buffer-live-p buf)
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf))
       (delete-directory dir t))))

(defun asciidoc-test-flat-text ()
  "Return the current buffer's text with runs of whitespace collapsed.
shr fills to the window, which is only a few columns wide in batch mode."
  (string-join (split-string (buffer-string)) " "))

(defun asciidoc-test-image-overlays ()
  "Return the inline image overlays in the current buffer."
  (seq-filter (lambda (ov) (overlay-get ov 'asciidoc-inline-image))
              (overlays-in (point-min) (point-max))))

(describe "Preview"
  (it "renders HTML with shr and keeps point where it was"
    (assume (libxml-available-p) "libxml2 not available")
    (let ((file (make-temp-file "asciidoc-test" nil ".html"))
          (source (current-buffer)))
      (unwind-protect
          (with-temp-buffer
            (with-temp-file file
              (insert "<html><body><h1>Title</h1><p>Some <b>bold</b> text.</p>"
                      "</body></html>"))
            (asciidoc--preview-render file source)
            (expect (asciidoc-test-flat-text)
                    :to-equal "Title Some bold text.")
            (goto-char 4)
            (asciidoc--preview-render file source)
            (expect (point) :to-equal 4))
        (delete-file file))))

  (it "renders the buffer into a preview buffer end to end"
    (assume (executable-find asciidoc-asciidoctor-command)
            "asciidoctor not installed")
    (assume (libxml-available-p) "libxml2 not available")
    (asciidoc-test-with-file-buffer "= Doc Title\n\nSome *bold* text.\n"
      (let (preview)
        (unwind-protect
            (progn
              (asciidoc--preview-update)
              (asciidoc-test-wait-for
               (lambda () (setq preview asciidoc--preview-buffer)))
              (expect (buffer-live-p preview) :to-be-truthy)
              (with-current-buffer preview
                (expect major-mode :to-be 'asciidoc-preview-mode)
                (expect asciidoc--preview-source :to-be buf)
                (expect (asciidoc-test-flat-text)
                        :to-equal "Doc Title Some bold text.")))
          (when (buffer-live-p preview) (kill-buffer preview))))))

  (it "previews unsaved edits"
    (assume (executable-find asciidoc-asciidoctor-command)
            "asciidoctor not installed")
    (assume (libxml-available-p) "libxml2 not available")
    (asciidoc-test-with-file-buffer "= Doc Title\n"
      (let (preview)
        (unwind-protect
            (progn
              (goto-char (point-max))
              (insert "\nNot saved yet.\n")
              (asciidoc--preview-update)
              (asciidoc-test-wait-for
               (lambda () (setq preview asciidoc--preview-buffer)))
              (expect (with-current-buffer preview (asciidoc-test-flat-text))
                      :to-match "Not saved yet\\."))
          (when (buffer-live-p preview) (kill-buffer preview))))))

  (it "reports an Asciidoctor failure instead of rendering"
    (assume (executable-find "false") "no `false' executable")
    (spy-on 'message)
    (let ((asciidoc-asciidoctor-command "false")
          called)
      (with-temp-buffer
        (insert "= T\n")
        (asciidoc--convert-to-html "/nonexistent/out.html" nil
                                   (lambda (ok) (setq called (list ok))))
        (asciidoc-test-wait-for (lambda () called))
        (expect called :to-equal '(nil))
        (expect 'message :to-have-been-called))))

  (it "makes a new preview buffer when the old one was killed"
    (assume (executable-find asciidoc-asciidoctor-command)
            "asciidoctor not installed")
    (assume (libxml-available-p) "libxml2 not available")
    (asciidoc-test-with-file-buffer "= Doc Title\n"
      (let ((dead (generate-new-buffer " *dead*")))
        (kill-buffer dead)
        (setq asciidoc--preview-buffer dead)
        (asciidoc--preview-update)
        (asciidoc-test-wait-for (lambda () (asciidoc--preview-live-buffer)))
        (let ((preview (asciidoc--preview-live-buffer)))
          (expect preview :to-be-truthy)
          (expect (with-current-buffer preview (asciidoc-test-flat-text))
                  :to-equal "Doc Title")
          (kill-buffer preview)))))

  (it "keeps its state when the major mode is set up again"
    (with-temp-buffer
      (let ((preview (generate-new-buffer " *preview*")))
        (unwind-protect
            (progn
              (setq asciidoc--preview-buffer preview)
              (add-hook 'after-save-hook #'asciidoc--preview-after-save nil t)
              (asciidoc-mode)
              (expect asciidoc--preview-buffer :to-be preview)
              (expect (memq #'asciidoc--preview-after-save after-save-hook)
                      :to-be-truthy))
          (kill-buffer preview)))))

  (it "refuses to preview a remote buffer"
    (with-temp-buffer
      (setq default-directory "/ssh:example.invalid:/tmp/")
      (expect (asciidoc--preview-check) :to-throw 'user-error)))

  (it "refreshes a live preview on save, unless told not to"
    (spy-on 'asciidoc--preview-update)
    (with-temp-buffer
      (let ((preview (generate-new-buffer " *preview*")))
        (unwind-protect
            (progn
              (asciidoc--preview-after-save)
              (expect 'asciidoc--preview-update :not :to-have-been-called)
              (setq asciidoc--preview-buffer preview)
              (let ((asciidoc-preview-refresh-on-save nil))
                (asciidoc--preview-after-save))
              (expect 'asciidoc--preview-update :not :to-have-been-called)
              (asciidoc--preview-after-save)
              (expect 'asciidoc--preview-update :to-have-been-called-times 1))
          (kill-buffer preview))
        ;; A killed preview buffer is not brought back by saving.
        (asciidoc--preview-after-save)
        (expect 'asciidoc--preview-update :to-have-been-called-times 1))))

  (it "re-renders from the preview buffer and complains when the source is gone"
    (spy-on 'asciidoc--preview-update)
    (let ((source (generate-new-buffer " *source*")))
      (with-temp-buffer
        (asciidoc-preview-mode)
        (setq asciidoc--preview-source source)
        (revert-buffer)
        (expect 'asciidoc--preview-update :to-have-been-called-times 1)
        (kill-buffer source)
        (expect (revert-buffer) :to-throw 'user-error))))

  (it "hands a self-contained page to the browser and cleans it up"
    (assume (executable-find asciidoc-asciidoctor-command)
            "asciidoctor not installed")
    (spy-on 'browse-url)
    (asciidoc-test-with-file-buffer "= Doc Title\n\nSome *bold* text.\n"
      (asciidoc-preview-in-browser)
      (asciidoc-test-wait-for
       (lambda () (> (length (spy-calls-all 'browse-url)) 0)))
      (expect 'browse-url :to-have-been-called-times 1)
      (let ((file asciidoc--preview-browser-file))
        (expect (spy-calls-args-for 'browse-url 0)
                :to-equal (list (browse-url-file-url file)))
        (expect (with-temp-buffer
                  (insert-file-contents file)
                  (buffer-string))
                :to-match "<strong>bold</strong>")
        (set-buffer-modified-p nil)
        (kill-buffer buf)
        (expect (file-exists-p file) :to-be nil)))))

;;; Inline images

(describe "Inline images"
  (it "finds block and inline image macros, but not other macros"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer
        (concat "= Doc\n\nimage::sunset.jpg[Sunset,300,200]\n\n"
                "Text image:icon.png[] and kbd:[F1].\n\n"
                "* item image:b.png[x]\n\n"
                "video::clip.mp4[]\n")
      (let ((macros (asciidoc--image-macros)))
        (expect (mapcar #'caddr macros)
                :to-have-same-items-as '("sunset.jpg" "icon.png" "b.png"))
        (pcase-dolist (`(,beg ,end ,target) macros)
          (expect (buffer-substring beg end)
                  :to-match (concat "\\`image::?" (regexp-quote target)
                                    "\\[.*\\]\\'"))))))

  (it "ignores image macros inside listing blocks"
    (asciidoc-test-assume-grammars)
    (with-asciidoc-buffer "= Doc\n\n----\nimage::no.png[]\n----\n"
      (expect (asciidoc--image-macros) :to-be nil)))

  (it "resolves targets next to the document or in imagesdir"
    (asciidoc-test-with-file-buffer "= Doc\n"
      (make-directory (expand-file-name "img" dir))
      (write-region "" nil (expand-file-name "a.png" dir))
      (write-region "" nil (expand-file-name "img/b.png" dir))
      (expect (asciidoc--image-file "a.png")
              :to-equal (expand-file-name "a.png" dir))
      (expect (asciidoc--image-file "b.png") :to-be nil)
      (expect (asciidoc--image-file "img") :to-be nil)
      (expect (asciidoc--image-file "https://example.com/a.png") :to-be nil)
      (expect (asciidoc--image-file "data:image/png;base64,AAAA") :to-be nil)
      (goto-char (point-max))
      (insert ":imagesdir: img\n")
      (expect (asciidoc--image-file "b.png")
              :to-equal (expand-file-name "img/b.png" dir))))

  (it "resolves targets in an Antora module's images directory"
    (asciidoc-test-with-file-buffer "= Doc\n"
      (make-directory (expand-file-name "modules/ROOT/pages" dir) t)
      (make-directory (expand-file-name "modules/ROOT/images" dir) t)
      (write-region "name: demo\n" nil (expand-file-name "antora.yml" dir))
      (write-region "" nil (expand-file-name "modules/ROOT/images/a.png" dir))
      (setq buffer-file-name
            (expand-file-name "modules/ROOT/pages/index.adoc" dir)
            default-directory (file-name-directory buffer-file-name))
      (expect (asciidoc--image-file "a.png")
              :to-equal (expand-file-name "modules/ROOT/images/a.png" dir))))

  (it "refuses to display images where the display cannot show them"
    (spy-on 'display-images-p :and-return-value nil)
    (with-temp-buffer
      (expect (asciidoc-display-inline-images) :to-throw 'user-error)))

  (it "refuses to display images without the grammars"
    (spy-on 'display-images-p :and-return-value t)
    (with-temp-buffer
      (expect (asciidoc-display-inline-images) :to-throw 'user-error)))

  (describe "on a graphical display"
    (before-each
      (spy-on 'display-images-p :and-return-value t)
      (spy-on 'image-flush)
      (spy-on 'message)
      (spy-on 'create-image :and-call-fake
              (lambda (file &rest _) (list 'image :file file))))

    (it "shows local images over their macros and toggles them off again"
      (asciidoc-test-assume-grammars)
      (asciidoc-test-with-file-buffer
          (concat "= Doc\n\nimage::a.png[A]\n\nimage::missing.png[]\n\n"
                  "See image:https://example.com/x.png[].\n")
        (write-region "" nil (expand-file-name "a.png" dir))
        (asciidoc-mode)
        (asciidoc-toggle-inline-images)
        (let ((ovs (asciidoc-test-image-overlays)))
          (expect (length ovs) :to-equal 1)
          (expect (buffer-substring (overlay-start (car ovs))
                                    (overlay-end (car ovs)))
                  :to-equal "image::a.png[A]")
          (expect (overlay-get (car ovs) 'display)
                  :to-equal (list 'image
                                  :file (expand-file-name "a.png" dir))))
        (asciidoc-toggle-inline-images)
        (expect (asciidoc-test-image-overlays) :to-be nil)))

    (it "removes images outside a narrowing too"
      (asciidoc-test-assume-grammars)
      (asciidoc-test-with-file-buffer
          "= Doc\n\n== One\n\nimage::a.png[A]\n\n== Two\n\nimage::a.png[B]\n"
        (write-region "" nil (expand-file-name "a.png" dir))
        (asciidoc-mode)
        (asciidoc-display-inline-images)
        (expect (length (asciidoc-test-image-overlays)) :to-equal 2)
        (goto-char (point-max))
        (asciidoc-narrow-to-section)
        (asciidoc-toggle-inline-images)
        (widen)
        (expect (asciidoc-test-image-overlays) :to-be nil)))

    (it "passes the configured maximum size on"
      (asciidoc-test-assume-grammars)
      (asciidoc-test-with-file-buffer "= Doc\n\nimage::a.png[A]\n"
        (write-region "" nil (expand-file-name "a.png" dir))
        (asciidoc-mode)
        (let ((asciidoc-max-image-size '(320 . 200)))
          (asciidoc-display-inline-images))
        (expect (cdddr (spy-calls-args-for 'create-image 0))
                :to-equal '(:max-width 320 :max-height 200))))

    (it "brings the macro text back when it is edited"
      (asciidoc-test-assume-grammars)
      (asciidoc-test-with-file-buffer "= Doc\n\nimage::a.png[A]\n"
        (write-region "" nil (expand-file-name "a.png" dir))
        (asciidoc-mode)
        (asciidoc-display-inline-images)
        (expect (length (asciidoc-test-image-overlays)) :to-equal 1)
        (goto-char (point-min))
        (search-forward "[A")
        (insert "n image")
        (expect (asciidoc-test-image-overlays) :to-be nil)))))

;;; Filling

(describe "Filling"
  (it "fills a paragraph containing a URL without a bogus comment prefix"
    (with-asciidoc-buffer
        "Visit https://example.com/a/b for more details about the project here.\n"
      (setq-local fill-column 40)
      (goto-char (point-min))
      (fill-paragraph)
      ;; The `//' inside the URL must not become a fill/comment prefix.
      (expect (string-match-p "^[ \t]*//" (buffer-string)) :to-be nil))))

;;; Heading commands

(describe "Heading commands"
  (cl-flet ((line-after (text cmd)
              (with-asciidoc-buffer text
                (goto-char (point-min))
                (funcall cmd)
                (buffer-substring-no-properties
                 (line-beginning-position) (line-end-position)))))

    (it "demotes a heading by adding a marker"
      (expect (line-after "== Section\n" #'asciidoc-demote-heading)
              :to-equal "=== Section"))

    (it "promotes a heading by removing a marker"
      (expect (line-after "=== Section\n" #'asciidoc-promote-heading)
              :to-equal "== Section"))

    (it "refuses to promote past the topmost level"
      (with-asciidoc-buffer "= Title\n"
        (goto-char (point-min))
        (expect (asciidoc-promote-heading) :to-throw 'user-error)))

    (it "refuses to demote past the deepest level"
      (with-asciidoc-buffer "====== Section\n"
        (goto-char (point-min))
        (expect (asciidoc-demote-heading) :to-throw 'user-error)))

    (it "errors when point is not on a heading"
      (with-asciidoc-buffer "Just a paragraph.\n"
        (goto-char (point-min))
        (expect (asciidoc-promote-heading) :to-throw 'user-error)))

    (it "ignores a heading-like line inside a listing block"
      (asciidoc-test-assume-grammars)
      (with-asciidoc-buffer "----\n== Not a heading\n----\n"
        (forward-line 1)
        (expect (asciidoc-demote-heading) :to-throw 'user-error)))))

;;; Keymap

(describe "Keymap"
  (it "binds org-style heading keys"
    (expect (keymap-lookup asciidoc-mode-map "M-<left>")
            :to-be 'asciidoc-promote-heading)
    (expect (keymap-lookup asciidoc-mode-map "M-<right>")
            :to-be 'asciidoc-demote-heading)
    (expect (keymap-lookup asciidoc-mode-map "C-c C-n")
            :to-be 'outline-next-visible-heading)
    (expect (keymap-lookup asciidoc-mode-map "C-c C-u")
            :to-be 'outline-up-heading))

  (it "binds the preview and inline image commands"
    (expect (keymap-lookup asciidoc-mode-map "C-c C-c p")
            :to-be 'asciidoc-preview)
    (expect (keymap-lookup asciidoc-mode-map "C-c C-c b")
            :to-be 'asciidoc-preview-in-browser)
    (expect (keymap-lookup asciidoc-mode-map "C-c C-x C-i")
            :to-be 'asciidoc-toggle-inline-images)))

(provide 'asciidoc-mode-test)
;;; asciidoc-mode-test.el ends here
