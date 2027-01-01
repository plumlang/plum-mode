;;; plum-mode-test.el --- Tests for plum-mode and plum-ts-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Elixpo and the Plumlang contributors
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; Run with `make test'.  The tests that need the `plum' binary, or the
;; tree-sitter-plum grammar, are skipped when it is missing.

;;; Code:

(require 'ert)
(require 'plum-mode)
(require 'plum-ts-mode)

(defconst plum-test-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this file.")

(defmacro plum-test-with-sample (mode &rest body)
  "Run BODY in a buffer holding test/sample.plum in MODE."
  (declare (indent 1))
  `(with-temp-buffer
     (insert-file-contents (expand-file-name "sample.plum" plum-test-dir))
     (funcall ,mode)
     (font-lock-ensure)
     ,@body))

(defun plum-test-face (text &optional offset nth)
  "Return the face at the NTH occurrence of TEXT, plus OFFSET characters."
  (save-excursion
    (goto-char (point-min))
    (search-forward text nil nil (or nth 1))
    (let ((face (get-text-property (+ (match-beginning 0) (or offset 0)) 'face)))
      (if (listp face) (car face) face))))

(defun plum-test-faces (mode)
  "Check the highlighting of the shared sample in MODE."
  (plum-test-with-sample mode
    ;; A block comment spans lines and nests.
    (should (eq (plum-test-face "nests ]#") 'font-lock-comment-face))
    (should (eq (plum-test-face "and \"strings\", plant") 'font-lock-comment-face))
    (should (eq (plum-test-face "seed math") 'font-lock-keyword-face))
    ;; Doc comments, and ### which is not one.
    (should (eq (plum-test-face "A doc comment") 'font-lock-doc-face))
    (should (eq (plum-test-face "Three hashes") 'font-lock-comment-face))
    ;; # and #[ in strings, comments after them.
    (should (eq (plum-test-face "not a comment\"") 'font-lock-string-face))
    (should (eq (plum-test-face "but this is" 0 1) 'font-lock-comment-face))
    (should (eq (plum-test-face "nor this") 'font-lock-string-face))
    (should (eq (plum-test-face "but this is ]#") 'font-lock-comment-face))
    ;; Strings inside interpolations do not end the string.
    (should (eq (plum-test-face "plant hash") 'font-lock-keyword-face))
    ;; Triple-quoted strings hold quotes and #.
    (should (eq (plum-test-face "red\",") 'font-lock-string-face))
    (should (eq (plum-test-face "still the string") 'font-lock-string-face))
    (should (eq (plum-test-face "\\t newline") 'font-lock-escape-face))
    ;; Declarations, keywords, values, numbers.
    (should (eq (plum-test-face "area(s: Shape)") 'font-lock-function-name-face))
    (should (eq (plum-test-face "tree Node") 'font-lock-keyword-face))
    (should (eq (plum-test-face "Node :" ) 'font-lock-type-face))
    (should (eq (plum-test-face "LIMIT = ") 'font-lock-constant-face))
    (should (eq (plum-test-face "0xdead_BEEF") 'font-lock-number-face))
    (should (eq (plum-test-face "good, bad") 'font-lock-constant-face))
    (should (eq (plum-test-face "spawn (") 'font-lock-keyword-face))
    (should (eq (plum-test-face "weak Node") 'font-lock-keyword-face))))

(defun plum-test-faces-2.4 (mode brace-face)
  "Check the highlighting of the syntax new in Plumlang 2.4 in MODE.
BRACE-FACE is the face of the braces of an interpolation."
  (plum-test-with-sample mode
    ;; A nested {width} or {precision} in a format is code, like an
    ;; interpolation; the format text around it stays a string.
    (should (eq (plum-test-face "{width}}|") brace-face))
    (should (eq (plum-test-face "}}|" 0) brace-face))
    (should (eq (plum-test-face "{count + 2}f") brace-face))
    (should (eq (plum-test-face ".{count + 2}f") 'font-lock-string-face))
    (should (eq (plum-test-face "f}|") 'font-lock-string-face))
    (should (eq (plum-test-face "{width * 2}") brace-face))
    ;; Raw strings: no escapes and no interpolations; r"..." ends at the
    ;; next quote, so a backslash before it is just a character.
    (should (eq (plum-test-face "r\"^") 'font-lock-string-face))
    (should (eq (plum-test-face "\\d+") 'font-lock-string-face))
    (should (eq (plum-test-face "{2,3}") 'font-lock-string-face))
    (should (eq (plum-test-face "# not a comment\"\nplant folder") 'font-lock-string-face))
    (should (eq (plum-test-face "\\\"\n" 0) 'font-lock-string-face))
    (should (eq (plum-test-face "plant doc") 'font-lock-keyword-face))
    (should (eq (plum-test-face "{\"name\": \"plum\", \"path") 'font-lock-string-face))
    (should (eq (plum-test-face "\\plum\\\"}") 'font-lock-string-face))
    (should (eq (plum-test-face "plant raw_block") 'font-lock-keyword-face))
    (should (eq (plum-test-face "\\n stays") 'font-lock-string-face))
    (should (eq (plum-test-face "{braces} stay") 'font-lock-string-face))
    (should (eq (plum-test-face "Operators") 'font-lock-comment-face))
    ;; Match arms on one line, separated by commas.
    (should (eq (plum-test-face "match count {") 'font-lock-keyword-face))
    (should (eq (plum-test-face "\"few\"") 'font-lock-string-face))
    (should (eq (plum-test-face "else => \"many\"") 'font-lock-keyword-face))
    (should (eq (plum-test-face "\"many\" }") 'font-lock-string-face))))

(ert-deftest plum-mode-faces ()
  (plum-test-faces #'plum-mode))

(defun plum-test-step-and-throw (mode)
  "Check `step' after a range and `throw' used as a value in MODE."
  (with-temp-buffer
    (insert "for n in 99..=0 step -1 {\n    drop(n)\n}\n"
            "plant step = 2\n"
            "plant evens = list(0..10 step step)\n"
            "for step in steps {\n    drop(step - 1)\n}\n"
            "plant v = maybe ?? throw ValueError(\"none\")\n")
    (funcall mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "step -1") 'font-lock-keyword-face))
    (should (eq (plum-test-face "step step") 'font-lock-keyword-face))
    (should-not (eq (plum-test-face "step)") 'font-lock-keyword-face))
    (should-not (eq (plum-test-face "step = 2") 'font-lock-keyword-face))
    (should-not (eq (plum-test-face "step in") 'font-lock-keyword-face))
    (should-not (eq (plum-test-face "step - 1") 'font-lock-keyword-face))
    (should (eq (plum-test-face "throw Value") 'font-lock-keyword-face))))

(ert-deftest plum-mode-step-and-throw ()
  (plum-test-step-and-throw #'plum-mode))

(defun plum-test-tuples (mode)
  "Check tuple declarations and items by number in MODE."
  (with-temp-buffer
    (insert "plant (q, r) = divmod(17, 5)\n"
            "root (LOW, HIGH) = (1, 10)\n"
            "plant ((x, y), _) = ((1, 2), \"x\")\n"
            "plant (w, h): (float, float) = (2, 3)\n"
            "drop(pair.0, pair?.1, nested.0.1, 0..10, 3.14)\n")
    (funcall mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "q, r") 'font-lock-variable-name-face))
    (should (eq (plum-test-face "r) =") 'font-lock-variable-name-face))
    (should (eq (plum-test-face "LOW") 'font-lock-constant-face))
    (should (eq (plum-test-face "HIGH") 'font-lock-constant-face))
    (should (eq (plum-test-face "x, y") 'font-lock-variable-name-face))
    (should (eq (plum-test-face "y)") 'font-lock-variable-name-face))
    (should (eq (plum-test-face "_)") 'font-lock-variable-name-face))
    (should (eq (plum-test-face "h): (") 'font-lock-variable-name-face))
    (should-not (eq (plum-test-face "float,") 'font-lock-variable-name-face))
    (should (eq (plum-test-face "pair.0" 5) 'font-lock-number-face))
    (should (eq (plum-test-face "?.1" 2) 'font-lock-number-face))
    ;; `nested.0.1' is two items, not the float `0.1'.
    (should (eq (plum-test-face "nested.0.1" 7) 'font-lock-number-face))
    (should-not (eq (plum-test-face "nested.0.1" 8) 'font-lock-number-face))
    (should (eq (plum-test-face "nested.0.1" 9) 'font-lock-number-face))
    (should (eq (plum-test-face "10,") 'font-lock-number-face))
    (should (eq (plum-test-face "3.14" 1) 'font-lock-number-face))))

(ert-deftest plum-mode-tuples ()
  (plum-test-tuples #'plum-mode))

(ert-deftest plum-mode-faces-2.4 ()
  (plum-test-faces-2.4 #'plum-mode 'font-lock-preprocessor-face))

(ert-deftest plum-mode-raw-strings ()
  (with-temp-buffer
    (insert "plant a = r\"C:\\\" # after a raw string\n"
            "plant b = bar\"x\" # after a name and a string\n"
            "plant c = \"{r\"}\"} # in the string\"\nplant d = 1\n"
            "plant e = r\"\"\"\n  \\ \"\" { #\n  \"\"\"\nplant f = 2\n"
            "plant g = r\"{x}\\n\"\n")
    (plum-mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "after a raw string") 'font-lock-comment-face))
    (should (eq (plum-test-face "bar\"") nil))
    (should (eq (plum-test-face "after a name") 'font-lock-comment-face))
    (should (eq (plum-test-face "in the string") 'font-lock-string-face))
    (should (eq (plum-test-face "plant d") 'font-lock-keyword-face))
    (should (eq (plum-test-face "\\ \"\" {") 'font-lock-string-face))
    (should (eq (plum-test-face "plant f") 'font-lock-keyword-face))
    (should (eq (plum-test-face "{x}") 'font-lock-string-face))
    (should (eq (plum-test-face "\\n\"\n") 'font-lock-string-face))
    ;; forward-sexp goes over a raw string whose last character is a backslash.
    (goto-char (point-min))
    (search-forward "= ")
    (forward-sexp)
    (should (looking-at " # after a raw string"))))

(ert-deftest plum-mode-interpolations-are-code ()
  ;; The code in an {interpolation} is highlighted as code; a format after
  ;; its `:' is text again, with {width} and {precision} code inside.
  (with-temp-buffer
    (insert "plant a = \"total {count + 1} of {xs.len()} items\"\n"
            "plant b = \"{x:>8} {y:<{w}.{p}f}\"\n"
            "plant c = \"{m[1:2]} {\"inner\"} {good}\"\n")
    (plum-mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "total") 'font-lock-string-face))
    (should (null (plum-test-face "count")))
    (should (eq (plum-test-face "1}") 'font-lock-number-face))
    (should (null (plum-test-face "xs.len")))
    (should (eq (plum-test-face " items") 'font-lock-string-face))
    (should (eq (plum-test-face ">8") 'font-lock-string-face))
    (should (null (plum-test-face "w}")))
    (should (eq (plum-test-face ".{p}") 'font-lock-string-face))
    (should (eq (plum-test-face "f}\"") 'font-lock-string-face))
    ;; A `:' inside brackets is not a format; a string inside is a string.
    (should (eq (plum-test-face "2]}") 'font-lock-number-face))
    (should (eq (plum-test-face "inner") 'font-lock-string-face))
    (should (eq (plum-test-face "good}") 'font-lock-constant-face))))

(ert-deftest plum-mode-unclosed-string-ends-with-its-line ()
  ;; As in the Plumlang lexer, a string without its closing quote ends with
  ;; its line instead of running on to the next quote.
  (with-temp-buffer
    (insert "plant a = \"no end\nplant b = 1\nplant c = \"x\"\n"
            "plant d = r\"raw no end\nplant e = 2\n")
    (plum-mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "no end") 'font-lock-string-face))
    (should (eq (plum-test-face "plant b") 'font-lock-keyword-face))
    (should (eq (plum-test-face "1\n") 'font-lock-number-face))
    (should (eq (plum-test-face "\"x\"") 'font-lock-string-face))
    (should (eq (plum-test-face "raw no end") 'font-lock-string-face))
    (should (eq (plum-test-face "plant e") 'font-lock-keyword-face))))

(ert-deftest plum-mode-nested-string-interpolations-are-code ()
  ;; A string inside an interpolation has interpolations of its own, and
  ;; their code is code too.
  (with-temp-buffer
    (insert "plant a = \"outer {\"inner {deep + 1}\"} done\"\n"
            "plant b = 2\n")
    (plum-mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "outer") 'font-lock-string-face))
    (should (eq (plum-test-face "inner") 'font-lock-string-face))
    (should (null (plum-test-face "deep")))
    (should (eq (plum-test-face "1}") 'font-lock-number-face))
    (should (eq (plum-test-face " done") 'font-lock-string-face))
    (should (eq (plum-test-face "plant b") 'font-lock-keyword-face))))

(ert-deftest plum-mode-backslash-outside-a-string-escapes-nothing ()
  ;; Half-typed code can leave a backslash outside any string.  The quote
  ;; after it still starts a string, and the code after the line is code.
  (with-temp-buffer
    (insert "if v.starts_with(\"\\\") and v.ends_with(\"\\\"\") {\n}\n"
            "plant a = 1\nplant b = \"s\"\n")
    (plum-mode)
    (font-lock-ensure)
    (should (eq (plum-test-face "plant a") 'font-lock-keyword-face))
    (should (eq (plum-test-face "1\n") 'font-lock-number-face))
    (should (eq (plum-test-face "\"s\"") 'font-lock-string-face))))

(ert-deftest plum-mode-sexp-skips-strings-and-comments ()
  (plum-test-with-sample #'plum-mode
    ;; From the `{' of the `trait Named' body, forward-sexp lands on its `}'.
    (goto-char (point-min))
    (search-forward "trait Named ")
    (forward-sexp)
    (should (looking-back "}" (1- (point))))
    (should (looking-at "\n\n## A doc comment"))))

(ert-deftest plum-mode-edits-update-comments-and-strings ()
  (with-temp-buffer
    (insert "plant a = 1\nplant b = 2 # note\nplant c = 3\n")
    (plum-mode)
    (font-lock-ensure)
    ;; Open a block comment: everything after it is comment.
    (goto-char (point-min))
    (insert "#[ ")
    (font-lock-ensure)
    (should (eq (plum-test-face "plant c") 'font-lock-comment-face))
    ;; Close it after the second line: the third is code again.
    (goto-char (point-min))
    (search-forward "note")
    (insert " ]#")
    (font-lock-ensure)
    (should (eq (plum-test-face "plant b") 'font-lock-comment-face))
    (should (eq (plum-test-face "plant c") 'font-lock-keyword-face))
    ;; A string with a nested string in an interpolation.
    (goto-char (point-max))
    (insert "plant d = \"{\"x\"} # in the string\"\nplant e = 5\n")
    (font-lock-ensure)
    (should (eq (plum-test-face "in the string") 'font-lock-string-face))
    (should (eq (plum-test-face "plant e") 'font-lock-keyword-face))
    ;; A line comment straight after a closing bracket.
    (insert "plant f = [0]# after a bracket\n")
    (font-lock-ensure)
    (should (eq (plum-test-face "after a bracket") 'font-lock-comment-face))))

(defconst plum-test-indented
  "tree Point {
    x: int
    branch norm() -> int {
        plant total = [
            self.x,
            self.x * 2,
        ]
        if total[0] > 0 {
            return total[1]
        } else {
            return 0
        }
    }
}
"
  "Code indented the way `plum fmt' indents it.")

(defun plum-test-indentation (mode)
  "Check that MODE re-indents flattened code as `plum fmt' does."
  (with-temp-buffer
    (insert (replace-regexp-in-string "^ +" "" plum-test-indented))
    (funcall mode)
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string) plum-test-indented))))

(ert-deftest plum-mode-indentation ()
  (plum-test-indentation #'plum-mode))

(defun plum-test-raw-string-indentation (mode)
  "Check that MODE leaves the lines of a raw string as they are."
  (with-temp-buffer
    (insert "branch f() {\nplant s = r\"\"\"\n  keep \\\n      this\n\"\"\"\n"
            "plant t = 1\n}\n")
    (funcall mode)
    (indent-region (point-min) (point-max))
    (should (equal (buffer-string)
                   (concat "branch f() {\n    plant s = r\"\"\"\n  keep \\\n"
                           "      this\n\"\"\"\n    plant t = 1\n}\n")))))

(ert-deftest plum-mode-raw-string-indentation ()
  (plum-test-raw-string-indentation #'plum-mode))

(ert-deftest plum-mode-format-buffer ()
  (skip-unless (executable-find plum-command))
  (with-temp-buffer
    (insert "branch f(x:int)->int{\nreturn x+1}\nplant y=f(1)\n")
    (plum-mode)
    (plum-format-buffer)
    (should (equal (buffer-string)
                   "branch f(x: int) -> int {\n    return x + 1\n}\n\nplant y = f(1)\n"))))

(ert-deftest plum-mode-format-buffer-keeps-broken-code ()
  (skip-unless (executable-find plum-command))
  (with-temp-buffer
    (insert "branch f( {\n")
    (plum-mode)
    (should-error (plum-format-buffer) :type 'user-error)
    (should (equal (buffer-string) "branch f( {\n"))))

(ert-deftest plum-mode-auto-mode ()
  (should (eq (assoc-default "x.plum" auto-mode-alist #'string-match) 'plum-mode)))

(ert-deftest plum-mode-eglot-starts-plum-lsp ()
  (skip-unless (executable-find plum-command))
  (require 'eglot)
  (let* ((dir (make-temp-file "plum-eglot" t))
         (file (expand-file-name "main.plum" dir))
         (eglot-sync-connect t)
         (eglot-autoreconnect nil))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "branch double(n: int) -> int => n * 2\nplant x: int = double(21)\n"))
          (with-current-buffer (find-file-noselect file)
            (let ((project-find-functions
                   (list (lambda (_) (cons 'transient dir)))))
              (apply #'eglot (eglot--guess-contact))
              (let ((server (eglot-current-server)))
                (should server)
                (should (equal (process-command (jsonrpc--process server))
                               (list plum-command "lsp")))
                ;; Hover on `double' in the second line.
                (goto-char (point-min))
                (search-forward "= double")
                (backward-char 2)
                (let ((hover (jsonrpc-request
                              server :textDocument/hover
                              (eglot--TextDocumentPositionParams))))
                  (should (string-match-p
                           "int"
                           (format "%S" (plist-get hover :contents)))))
                (eglot-shutdown server)))
            (set-buffer-modified-p nil)
            (kill-buffer)))
      (delete-directory dir t))))

;;; plum-ts-mode

(defun plum-test-grammar-ready ()
  "Return non-nil if the Plumlang tree-sitter grammar can be loaded."
  (and (fboundp 'treesit-available-p)
       (treesit-available-p)
       (treesit-language-available-p 'plum)))

(ert-deftest plum-ts-mode-faces ()
  (skip-unless (plum-test-grammar-ready))
  (plum-test-faces #'plum-ts-mode))

(defun plum-test-grammar-2.4-ready ()
  "Return non-nil if the grammar can be loaded and knows Plumlang 2.4."
  (and (plum-test-grammar-ready)
       (plum-ts-mode--grammar-has-raw-strings-p)))

(ert-deftest plum-ts-mode-faces-2.4 ()
  (skip-unless (plum-test-grammar-2.4-ready))
  (plum-test-faces-2.4 #'plum-ts-mode 'font-lock-misc-punctuation-face)
  (plum-test-with-sample #'plum-ts-mode
    ;; The code in a nested {width} is not string.
    (should-not (eq (plum-test-face "width}}|") 'font-lock-string-face))))

(ert-deftest plum-ts-mode-step-and-throw ()
  (skip-unless (and (plum-test-grammar-ready) (plum-ts-mode--grammar-has-step-p)))
  (plum-test-step-and-throw #'plum-ts-mode))

(ert-deftest plum-ts-mode-tuples ()
  (skip-unless (and (plum-test-grammar-ready) (plum-ts-mode--grammar-has-tuples-p)))
  (plum-test-tuples #'plum-ts-mode))

(ert-deftest plum-ts-mode-indentation ()
  (skip-unless (plum-test-grammar-ready))
  (plum-test-indentation #'plum-ts-mode))

(ert-deftest plum-ts-mode-raw-string-indentation ()
  (skip-unless (plum-test-grammar-2.4-ready))
  (plum-test-raw-string-indentation #'plum-ts-mode))

(ert-deftest plum-ts-mode-imenu ()
  (skip-unless (plum-test-grammar-ready))
  (plum-test-with-sample #'plum-ts-mode
    (let ((index (funcall imenu-create-index-function)))
      (should (assoc "Branch" index))
      (should (assoc "Tree" index)))))

(provide 'plum-mode-test)
;;; plum-mode-test.el ends here
