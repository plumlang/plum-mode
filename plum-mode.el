;;; plum-mode.el --- Major mode for the Plumlang programming language -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Elixpo and the Plumlang contributors

;; Author: Ayushman Bhattacharya <ayushman.elixpo@gmail.com>
;; Maintainer: Ayushman Bhattacharya <ayushman.elixpo@gmail.com>
;; Version: 1.0.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages
;; URL: https://github.com/plumlang/plum-mode
;; SPDX-License-Identifier: Apache-2.0

;; This file is not part of GNU Emacs.

;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;;; Commentary:

;; A major mode for editing Plumlang (https://plum.elixpo.com) source
;; files, `*.plum'.
;;
;; - Highlighting of keywords, declarations, types, constants, numbers,
;;   strings with {interpolation}, `#' comments, nested `#[ ... ]#'
;;   block comments and `##' doc comments.
;; - Indentation by brackets.
;; - `plum-format-buffer' (C-c C-f) runs `plum fmt --stdin';
;;   `plum-format-on-save-mode' runs it before every save.
;; - `plum-run' (C-c C-r) and `plum-check' (C-c C-c) run the file in a
;;   compilation buffer.
;; - The language server, `plum lsp', is registered with Eglot (and with
;;   lsp-mode, if that is installed): M-x eglot in a Plumlang buffer.
;;
;; `plum-ts-mode', in plum-ts-mode.el, is the tree-sitter based variant.
;;
;; The `plum' binary comes from https://github.com/plumlang/plumlang.

;;; Code:

(require 'rx)

(defgroup plum nil
  "Support for the Plumlang programming language."
  :group 'languages
  :prefix "plum-"
  :link '(url-link :tag "Website" "https://plum.elixpo.com")
  :link '(url-link :tag "Repository" "https://github.com/plumlang/plum-mode"))

(defcustom plum-command "plum"
  "The `plum' executable: a name looked up in variable `exec-path', or a path."
  :type 'string
  :group 'plum)

(defcustom plum-indent-offset 4
  "Number of columns for each level of indentation in Plumlang code."
  :type 'natnum
  :safe #'natnump
  :group 'plum)

;;; Syntax

(defvar plum-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; `#' starts a comment that runs to the end of the line.  `#[ ... ]#'
    ;; block comments and strings are marked by `plum-syntax-propertize',
    ;; because block comments nest and strings may contain other strings
    ;; inside {interpolations}.
    (modify-syntax-entry ?# "<" table)
    (modify-syntax-entry ?\n ">" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\\ "\\" table)
    (modify-syntax-entry ?' "." table)
    (modify-syntax-entry ?_ "_" table)
    (dolist (c '(?+ ?- ?* ?/ ?% ?= ?< ?> ?& ?| ?^ ?~ ?! ?? ?: ?, ?. ?@ ?$))
      (modify-syntax-entry c "." table))
    table)
  "Syntax table for `plum-mode'.")

(defun plum--put-fence (pos syntax)
  "Give the character at POS the syntax class SYNTAX, a string."
  (put-text-property pos (1+ pos) 'syntax-table (string-to-syntax syntax)))

(defun plum--skip-block-comment (limit)
  "Move past the block comment whose `#[' point is just after.
Block comments nest.  Return non-nil if the comment is closed before
LIMIT, nil if it is not (point is then at LIMIT)."
  (let ((depth 1))
    (while (and (> depth 0) (re-search-forward (rx (or "#[" "]#")) limit 'move))
      (setq depth (if (equal (match-string 0) "#[") (1+ depth) (1- depth))))
    (= depth 0)))

(defun plum--skip-string (triple limit)
  "Move past the string literal whose opening quote point is just after.
TRIPLE is non-nil for a \"\"\" string.  Interpolations, {...}, may hold
code with brackets and strings of their own.  Return non-nil if the
string is closed before LIMIT; otherwise leave point at the end of the
line (an ordinary string) or at LIMIT (a triple-quoted one) and return
nil."
  (let ((depth 0) (done nil) (closed nil))
    (while (and (not done) (< (point) limit))
      (let ((c (char-after)))
        (cond
         ((and (= depth 0) (eq c ?\\))
          (forward-char (min 2 (- limit (point)))))
         ((and (= depth 0) triple (looking-at "\"\"\""))
          (forward-char 3)
          (setq done t closed t))
         ((and (= depth 0) (not triple) (eq c ?\"))
          (forward-char 1)
          (setq done t closed t))
         ((and (not triple) (eq c ?\n))
          (setq done t))
         ((eq c ?{)
          (setq depth (1+ depth))
          (forward-char 1))
         ((and (> depth 0) (eq c ?}))
          (setq depth (1- depth))
          (forward-char 1))
         ((and (> depth 0) (eq c ?\"))
          (let ((inner-triple (looking-at "\"\"\"")))
            (forward-char (if inner-triple 3 1))
            (plum--skip-string inner-triple limit)))
         (t (forward-char 1)))))
    closed))

(defun plum-syntax-propertize (start end)
  "Mark the strings and block comments between START and END.
A string becomes a pair of string fences, so that quotes inside its
{interpolations} do not end it; a block comment becomes a pair of
comment fences around its nested parts."
  (goto-char start)
  ;; If START is inside a string or block comment, scan it again from its
  ;; beginning.
  (let ((ppss (syntax-ppss start)))
    (when (and (nth 8 ppss)
               (or (nth 3 ppss)
                   (eq (char-after (nth 8 ppss)) ?#)))
      (goto-char (nth 8 ppss))))
  (let ((limit (point-max)))
    (while (and (< (point) end)
                (re-search-forward (rx (or "\"" "#[")) end t))
      (let* ((beg (match-beginning 0))
             (ppss (save-excursion (syntax-ppss beg))))
        (cond
         ;; Inside a comment, or an ordinary string ("#[" in a string).
         ((or (nth 4 ppss) (nth 3 ppss)))
         ((eq (char-after beg) ?#)
          (if (plum--skip-block-comment limit)
              (progn (plum--put-fence beg "!")
                     (plum--put-fence (1- (point)) "!"))
            ;; An unclosed block comment runs to the end of the buffer.
            (plum--put-fence beg "!")))
         (t
          (let ((triple (save-excursion (goto-char beg) (looking-at "\"\"\""))))
            (goto-char (+ beg (if triple 3 1)))
            (if (plum--skip-string triple limit)
                (progn (plum--put-fence beg "|")
                       (plum--put-fence (1- (point)) "|"))
              ;; Unclosed: leave it to the syntax table and go on.
              (goto-char (min (point) (line-end-position 1)))
              (when (< (point) (1+ beg)) (goto-char (1+ beg)))))))))))

;;; Font lock

(defconst plum-keywords
  '("and" "as" "branch" "break" "catch" "continue" "else" "finally" "for"
    "if" "in" "is" "kind" "match" "not" "or" "plant" "return" "root"
    "seed" "spawn" "throw" "trait" "tree" "try" "weak" "while")
  "Plumlang keywords, except those that are values.")

(defconst plum-constants
  '("good" "bad" "true" "false" "none")
  "Plumlang keywords that are values.")

(defconst plum-builtin-functions
  '("drop" "ask" "len" "type_of" "assert" "exit" "int" "float" "str" "byte"
    "set")
  "Plumlang functions that need no `seed'.")

(defconst plum-builtin-types
  '("int" "float" "bool" "str" "byte" "list" "map" "set" "Channel" "Task"
    "Json")
  "Plumlang types that need no `seed'.")

(defconst plum--identifier (rx (in "A-Za-z_") (* (in "A-Za-z0-9_")))
  "A regexp matching one Plumlang name.")

(defun plum--match-interpolation (limit)
  "Find the next {interpolation} in a string before LIMIT.
Set the match data to the braces: group 1 the opening one, group 2 the
closing one."
  (let (found)
    (while (and (not found) (re-search-forward "{" limit t))
      (let ((open (match-beginning 0)))
        (when (and (nth 3 (save-excursion (syntax-ppss open)))
                   (not (eq (char-before open) ?\\)))
          (let ((depth 1))
            (while (and (> depth 0) (< (point) limit))
              (let ((c (char-after)))
                (cond ((eq c ?\\) (forward-char 1))
                      ((eq c ?{) (setq depth (1+ depth)))
                      ((eq c ?}) (setq depth (1- depth)))))
              (forward-char 1))
            (when (= depth 0)
              (set-match-data (list open (point)
                                    open (1+ open)
                                    (1- (point)) (point)))
              (setq found t))))))
    found))

(defun plum--match-escape (limit)
  "Find the next escape sequence in a string before LIMIT."
  (let (found)
    (while (and (not found)
                (re-search-forward
                 (rx "\\" (or (in "ntr0\\\"{}")
                              (seq "u{" (** 1 6 hex-digit) "}")))
                 limit t))
      (when (nth 3 (save-excursion (syntax-ppss (match-beginning 0))))
        (setq found t)))
    found))

(defvar plum-font-lock-keywords
  `(;; Declarations: the name after the keyword.
    (,(concat "\\_<branch[ \t]+\\(" plum--identifier "\\)")
     (1 'font-lock-function-name-face))
    (,(concat "\\_<\\(?:tree\\|trait\\|kind\\)[ \t]+\\(" plum--identifier "\\)")
     (1 'font-lock-type-face))
    (,(concat "\\_<root[ \t]+\\(" plum--identifier "\\)")
     (1 'font-lock-constant-face))
    (,(concat "\\_<plant[ \t]+\\(" plum--identifier "\\)")
     (1 'font-lock-variable-name-face))
    (,(concat "\\_<seed[ \t]+\\(\\.\\.?/[^ \t\n#]*\\|"
              plum--identifier "\\(?:\\." plum--identifier "\\)*\\)")
     (1 'font-lock-constant-face))
    ;; Keywords and the keyword values.
    (,(regexp-opt plum-keywords 'symbols) (0 'font-lock-keyword-face))
    (,(regexp-opt plum-constants 'symbols) (0 'font-lock-constant-face))
    (,(rx symbol-start (or "self" "super") symbol-end) (0 'font-lock-builtin-face))
    ;; Calls of the built-in functions, then the built-in types.
    (,(concat "\\_<\\(" (regexp-opt plum-builtin-functions) "\\)\\_>[ \t]*(")
     (1 'font-lock-builtin-face))
    (,(regexp-opt plum-builtin-types 'symbols) (0 'font-lock-type-face))
    ;; CONSTANTS, then Types.
    (,(rx symbol-start (* "_") upper (* (in "A-Z0-9_")) symbol-end)
     (0 'font-lock-constant-face))
    (,(rx symbol-start (* "_") upper (* (in "A-Za-z0-9_")) symbol-end)
     (0 'font-lock-type-face))
    ;; Numbers.
    (,(rx symbol-start
          (or (seq "0" (in "xX") xdigit (* (? "_") xdigit))
              (seq "0" (in "oO") (in "0-7") (* (? "_") (in "0-7")))
              (seq "0" (in "bB") (in "01") (* (? "_") (in "01")))
              (seq digit (* (? "_") digit)
                   (? "." digit (* (? "_") digit))
                   (? (in "eE") (? (in "+-")) digit (* (? "_") digit))))
          symbol-end)
     (0 'font-lock-number-face))
    ;; Calls of other functions.
    (,(concat "\\_<\\(" plum--identifier "\\)[ \t]*(")
     (1 'font-lock-function-call-face))
    ;; Inside strings: escapes and the braces of interpolations.
    (plum--match-escape (0 'font-lock-escape-face t))
    (plum--match-interpolation
     (1 'font-lock-preprocessor-face t)
     (2 'font-lock-preprocessor-face t)))
  "Highlighting for `plum-mode'.")

(defun plum-font-lock-syntactic-face-function (state)
  "Return the face for the string or comment described by STATE.
A comment that starts with exactly two `#' documents what follows it."
  (cond
   ((nth 3 state) 'font-lock-string-face)
   ((save-excursion
      (goto-char (nth 8 state))
      (looking-at (rx "##" (or (not (in "#")) eol))))
    'font-lock-doc-face)
   (t 'font-lock-comment-face)))

;;; Indentation

(defun plum--indentation-of (pos)
  "Return the indentation of the line holding POS."
  (save-excursion (goto-char pos) (current-indentation)))

(defun plum-calculate-indentation ()
  "Return the column the current line should be indented to.
Return nil when the line starts inside a string or block comment, whose
indentation is the author's."
  (save-excursion
    (beginning-of-line)
    (let* ((ppss (syntax-ppss))
           (open (nth 1 ppss)))
      (cond
       ((or (nth 3 ppss) (nth 4 ppss)) nil)
       ((null open) 0)
       (t
        (skip-chars-forward " \t")
        (let ((base (plum--indentation-of open)))
          (if (memq (char-after) '(?\} ?\] ?\)))
              base
            (+ base plum-indent-offset))))))))

(defun plum-indent-line ()
  "Indent the current line of Plumlang code."
  (interactive)
  (let ((column (plum-calculate-indentation)))
    (if (null column)
        'noindent
      (if (<= (current-column) (current-indentation))
          (indent-line-to column)
        (save-excursion (indent-line-to column))))))

;;; Formatting

(defun plum--format-region-contents (beg end)
  "Return the text between BEG and END formatted by `plum fmt --stdin'.
Signal a `user-error' when the code has syntax errors, after showing
them in the *plum fmt* buffer."
  (let ((input (buffer-substring-no-properties beg end))
        (file buffer-file-name)
        (stderr (make-temp-file "plum-fmt"))
        (default-directory (if (and default-directory
                                    (file-directory-p default-directory))
                               default-directory
                             temporary-file-directory)))
    (unwind-protect
        (with-temp-buffer
          (insert input)
          (let* ((coding-system-for-read 'utf-8)
                 (coding-system-for-write 'utf-8)
                 (status (call-process-region (point-min) (point-max)
                                              plum-command t
                                              (list t stderr) nil
                                              "fmt" "--stdin")))
            (if (eql status 0)
                (buffer-string)
              (with-current-buffer (get-buffer-create "*plum fmt*")
                (let ((inhibit-read-only t))
                  (erase-buffer)
                  (insert-file-contents stderr)
                  ;; Name the file, so that the errors lead to it.
                  (when file
                    (goto-char (point-min))
                    (while (search-forward "<stdin>" nil t)
                      (replace-match file t t))))
                (goto-char (point-min))
                (compilation-mode)
                (display-buffer (current-buffer)))
              (user-error "The code has errors, so it was not formatted; see *plum fmt*"))))
      (delete-file stderr))))

;;;###autoload
(defun plum-format-buffer ()
  "Format the current buffer with `plum fmt --stdin'.
The buffer is changed only where the formatted text differs, so point,
marks and undo history keep their places."
  (interactive)
  (unless (executable-find plum-command)
    (user-error "Cannot find `%s'; install it or set `plum-command'" plum-command))
  (let ((formatted (plum--format-region-contents (point-min) (point-max)))
        (source (current-buffer)))
    (with-temp-buffer
      (insert formatted)
      (let ((result (current-buffer)))
        (with-current-buffer source
          (unless (string= formatted
                           (buffer-substring-no-properties (point-min) (point-max)))
            ;; Obsolete in Emacs 31 in favour of `replace-region-contents',
            ;; whose arguments differ before 31.
            (with-suppressed-warnings ((obsolete replace-buffer-contents))
              (replace-buffer-contents result))))))))

;;;###autoload
(define-minor-mode plum-format-on-save-mode
  "Format Plumlang buffers with `plum fmt' before saving them."
  :lighter " PlumFmt"
  :group 'plum
  (if plum-format-on-save-mode
      (add-hook 'before-save-hook #'plum-format-buffer nil t)
    (remove-hook 'before-save-hook #'plum-format-buffer t)))

;;; Running

(defun plum--compile (subcommand)
  "Run `plum SUBCOMMAND' on the current file in a compilation buffer."
  (unless buffer-file-name
    (user-error "This buffer is not visiting a file"))
  (when (buffer-modified-p) (save-buffer))
  (compile (mapconcat #'shell-quote-argument
                      (list plum-command subcommand
                            (file-local-name buffer-file-name))
                      " ")))

(defun plum-run ()
  "Run the current file with `plum run'."
  (interactive)
  (plum--compile "run"))

(defun plum-check ()
  "Report the errors in the current file with `plum check'."
  (interactive)
  (plum--compile "check"))

;;; Language server

(defun plum--lsp-command (&rest _)
  "Return the command that starts the Plumlang language server."
  (list plum-command "lsp"))

(defvar eglot-server-programs)

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((plum-mode (plum-ts-mode :language-id "plum"))
                 . plum--lsp-command)))

(defvar lsp-language-id-configuration)
(declare-function lsp-register-client "ext:lsp-mode" (client))
(declare-function make-lsp-client "ext:lsp-mode" (&rest args))
(declare-function lsp-stdio-connection "ext:lsp-mode" (command &optional test-command))
(declare-function lsp-activate-on "ext:lsp-mode" (&rest languages))

(with-eval-after-load 'lsp-mode
  (add-to-list 'lsp-language-id-configuration '(plum-mode . "plum"))
  (add-to-list 'lsp-language-id-configuration '(plum-ts-mode . "plum"))
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection #'plum--lsp-command)
                    :activation-fn (lsp-activate-on "plum")
                    :server-id 'plum-lsp)))

;;; The mode

(defvar plum-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-f") #'plum-format-buffer)
    (define-key map (kbd "C-c C-r") #'plum-run)
    (define-key map (kbd "C-c C-c") #'plum-check)
    map)
  "Keymap for `plum-mode' and `plum-ts-mode'.")

(defun plum--setup-common ()
  "Set up what `plum-mode' and `plum-ts-mode' share."
  (setq-local comment-start "# ")
  (setq-local comment-start-skip (rx "#" (? "[") (* (in "#")) (* blank)))
  (setq-local comment-end "")
  (setq-local comment-use-syntax t)
  (setq-local syntax-propertize-function #'plum-syntax-propertize)
  (setq-local parse-sexp-lookup-properties t)
  (setq-local indent-tabs-mode nil)
  (setq-local tab-width plum-indent-offset)
  (setq-local electric-indent-chars
              (append '(?\} ?\] ?\)) electric-indent-chars)))

;;;###autoload
(define-derived-mode plum-mode prog-mode "Plum"
  "Major mode for editing Plumlang code.

\\{plum-mode-map}"
  :group 'plum
  :syntax-table plum-mode-syntax-table
  (plum--setup-common)
  (setq-local font-lock-defaults
              '(plum-font-lock-keywords
                nil nil nil nil
                (font-lock-syntactic-face-function
                 . plum-font-lock-syntactic-face-function)))
  (setq-local indent-line-function #'plum-indent-line)
  (setq-local imenu-generic-expression
              `(("Branches" ,(concat "^[ \t]*branch[ \t]+\\(" plum--identifier "\\)") 1)
                ("Types" ,(concat "^[ \t]*\\(?:tree\\|trait\\|kind\\)[ \t]+\\("
                                  plum--identifier "\\)")
                 1)
                ("Constants" ,(concat "^root[ \t]+\\(" plum--identifier "\\)") 1))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.plum\\'" . plum-mode))

(provide 'plum-mode)
;;; plum-mode.el ends here
