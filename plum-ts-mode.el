;;; plum-ts-mode.el --- Tree-sitter mode for the Plumlang programming language -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Elixpo and the Plumlang contributors

;; Author: Ayushman Bhattacharya <ayushman.elixpo@gmail.com>
;; Maintainer: Ayushman Bhattacharya <ayushman.elixpo@gmail.com>
;; Version: 1.0.0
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

;; `plum-ts-mode' edits Plumlang code with the tree-sitter-plum grammar
;; (https://github.com/plumlang/tree-sitter-plum): highlighting,
;; indentation, Imenu and defun navigation come from the syntax tree.
;; Formatting, running and the language server are the same as in
;; `plum-mode'.
;;
;; Install the grammar once with M-x plum-ts-mode-install-grammar (it
;; needs git and a C compiler), then use the mode for .plum files:
;;
;;   (add-to-list 'major-mode-remap-alist '(plum-mode . plum-ts-mode))

;;; Code:

(require 'treesit)
(require 'plum-mode)

(defcustom plum-ts-mode-indent-offset plum-indent-offset
  "Number of columns for each level of indentation in `plum-ts-mode'."
  :type 'natnum
  :safe #'natnump
  :group 'plum)

(defconst plum-ts-mode-grammar-source
  '(plum "https://github.com/plumlang/tree-sitter-plum" "v1.0.1")
  "Where `treesit-install-language-grammar' finds the Plumlang grammar.")

(add-to-list 'treesit-language-source-alist plum-ts-mode-grammar-source)

;;;###autoload
(defun plum-ts-mode-install-grammar ()
  "Download, compile and install the tree-sitter-plum grammar."
  (interactive)
  (add-to-list 'treesit-language-source-alist plum-ts-mode-grammar-source)
  (treesit-install-language-grammar 'plum))

;;; Highlighting

(defconst plum-ts-mode--builtin-functions
  (concat "\\`" (regexp-opt plum-builtin-functions) "\\'")
  "A regexp matching the name of a built-in function.")

(defconst plum-ts-mode--builtin-types
  (concat "\\`" (regexp-opt plum-builtin-types) "\\'")
  "A regexp matching the name of a built-in type.")

(defun plum-ts-mode--fontify-format (node override start end &rest _)
  "Fontify the format NODE as a string, except the code nested in it.
A {width} or {precision} in a format is an interpolation, highlighted as
code.  OVERRIDE, START and END are as in `treesit-fontify-with-override'."
  (let ((from (treesit-node-start node)))
    (dolist (child (treesit-node-children node t))
      (treesit-fontify-with-override
       from (treesit-node-start child) 'font-lock-string-face override start end)
      (setq from (treesit-node-end child)))
    (treesit-fontify-with-override
     from (treesit-node-end node) 'font-lock-string-face override start end)))

(defvar plum-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'plum
   :feature 'comment
   '([(comment) (block_comment)] @font-lock-comment-face
     (doc_comment) @font-lock-doc-face)

   :language 'plum
   :feature 'escape-sequence
   :override t
   '((escape_sequence) @font-lock-escape-face)

   :language 'plum
   :feature 'string
   '((string ["\"" "\"\"\""] @font-lock-string-face)
     (string_content) @font-lock-string-face
     (format_specifier) @plum-ts-mode--fontify-format
     (interpolation ["{" "}"] @font-lock-misc-punctuation-face)
     (seed_statement path: (relative_path) @font-lock-string-face))

   :language 'plum
   :feature 'keyword
   '(["and" "as" "branch" "catch" "else" "finally" "for" "if" "in" "is"
      "kind" "match" "not" "or" "plant" "return" "root" "seed" "spawn"
      "throw" "trait" "tree" "try" "weak" "while"
      (break_statement) (continue_statement)]
     @font-lock-keyword-face
     [(self) (super)] @font-lock-builtin-face)

   :language 'plum
   :feature 'definition
   '((function_declaration name: (identifier) @font-lock-function-name-face)
     (method_declaration name: (identifier) @font-lock-function-name-face)
     (tree_declaration name: (type_identifier) @font-lock-type-face)
     (trait_declaration name: (type_identifier) @font-lock-type-face)
     (kind_declaration name: (type_identifier) @font-lock-type-face)
     (kind_case name: (identifier) @font-lock-constant-face)
     (constant_declaration name: (identifier) @font-lock-constant-face)
     (variable_declaration name: (identifier) @font-lock-variable-name-face)
     (field_declaration name: (identifier) @font-lock-property-name-face)
     (parameter name: (identifier) @font-lock-variable-name-face)
     (lambda_parameter name: (identifier) @font-lock-variable-name-face)
     (catch_clause name: (identifier) @font-lock-variable-name-face)
     (seed_statement path: (module_path (identifier) @font-lock-constant-face))
     (seed_statement alias: (identifier) @font-lock-constant-face))

   :language 'plum
   :feature 'constant
   '([(boolean) (none)] @font-lock-constant-face
     (wildcard) @font-lock-constant-face
     ((identifier) @font-lock-constant-face
      (:match "\\`_*[A-Z][A-Z0-9_]*\\'" @font-lock-constant-face)))

   :language 'plum
   :feature 'type
   `(((type_identifier) @font-lock-builtin-face
      (:match ,plum-ts-mode--builtin-types @font-lock-builtin-face))
     (type_identifier) @font-lock-type-face
     (scoped_type module: (identifier) @font-lock-constant-face)
     ((identifier) @font-lock-type-face
      (:match "\\`_*[A-Z]" @font-lock-type-face)))

   :language 'plum
   :feature 'number
   '([(integer) (float)] @font-lock-number-face)

   :language 'plum
   :feature 'builtin
   `(((call_expression function: (identifier) @font-lock-builtin-face)
      (:match ,plum-ts-mode--builtin-functions @font-lock-builtin-face)))

   :language 'plum
   :feature 'function
   '((call_expression function: (identifier) @font-lock-function-call-face)
     (call_expression
      function: (member_expression field: (identifier) @font-lock-function-call-face)))

   :language 'plum
   :feature 'property
   '((member_expression field: (identifier) @font-lock-property-use-face)
     (keyword_argument name: (identifier) @font-lock-property-use-face))

   :language 'plum
   :feature 'operator
   '(["+" "-" "*" "/" "//" "%" "**" "&" "|" "^" "~" "<<" ">>" "==" "!="
      "<" "<=" ">" ">=" "=" "+=" "-=" "*=" "/=" "//=" "%=" "**=" "&=" "|="
      "^=" "<<=" ">>=" "??" "?." "?" ".." "..=" "->" "=>"]
     @font-lock-operator-face)

   :language 'plum
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

   :language 'plum
   :feature 'delimiter
   '(["," "." ":"] @font-lock-delimiter-face)

   :language 'plum
   :feature 'variable
   '((identifier) @font-lock-variable-use-face))
  "Tree-sitter highlighting for `plum-ts-mode'.")

(defvar plum-ts-mode--raw-string-font-lock-settings
  (treesit-font-lock-rules
   :language 'plum
   :feature 'string
   '((raw_string) @font-lock-string-face))
  "Highlighting for raw strings, which older grammars do not have.")

(defvar plum-ts-mode--step-font-lock-settings
  (treesit-font-lock-rules
   :language 'plum
   :feature 'keyword
   '((range_expression "step" @font-lock-keyword-face)))
  "Highlighting for `step' after a range, which older grammars do not have.")

(defun plum-ts-mode--grammar-has-step-p ()
  "Return non-nil if the installed grammar knows ranges with a step."
  (condition-case nil
      (progn (treesit-query-compile 'plum '((range_expression "step" @step)) t) t)
    (treesit-query-error nil)))

(defvar plum-ts-mode--tuple-font-lock-settings
  (treesit-font-lock-rules
   :language 'plum
   :feature 'definition
   :override t
   '((constant_declaration
      name: (tuple_pattern [(identifier) (wildcard)] @font-lock-constant-face))
     (constant_declaration
      name: (tuple_pattern
             (tuple_pattern [(identifier) (wildcard)] @font-lock-constant-face)))
     (variable_declaration
      name: (tuple_pattern [(identifier) (wildcard)] @font-lock-variable-name-face))
     (variable_declaration
      name: (tuple_pattern
             (tuple_pattern [(identifier) (wildcard)] @font-lock-variable-name-face)))))
  "Highlighting for `plant (q, r) = ...', which older grammars do not have.
Each name in the brackets, one level of nested brackets included, is
declared like the name after `plant' or `root'.")

(defun plum-ts-mode--grammar-has-tuples-p ()
  "Return non-nil if the installed grammar knows tuple patterns."
  (condition-case nil
      (progn (treesit-query-compile 'plum '((tuple_pattern) @tuple) t) t)
    (treesit-query-error nil)))

(defun plum-ts-mode--grammar-has-raw-strings-p ()
  "Return non-nil if the installed grammar knows raw strings.
Older versions of tree-sitter-plum do not have the `raw_string' node."
  (condition-case nil
      (progn (treesit-query-compile 'plum '((raw_string) @raw) t) t)
    (treesit-query-error nil)))

;;; Indentation

(defvar plum-ts-mode--indent-rules
  `((plum
     ((parent-is "source_file") column-0 0)
     ((parent-is ,(rx bos (or "string" "string_content" "raw_string"
                              "block_comment")
                      eos))
      no-indent 0)
     ((node-is ,(rx bos (or "}" "]" ")") eos)) parent-bol 0)
     ((parent-is ,(rx bos (or "block" "tree_body" "kind_body" "match_block"
                              "import_list" "list" "map" "arguments"
                              "parameters" "lambda_parameters"
                              "type_arguments" "parameter_types")
                      eos))
      parent-bol plum-ts-mode-indent-offset)
     (catch-all parent-bol 0)))
  "Tree-sitter indentation rules for `plum-ts-mode'.")

;;; Navigation

(defun plum-ts-mode--defun-name (node)
  "Return the name of the declaration NODE, or nil."
  (when-let* ((name (treesit-node-child-by-field-name node "name")))
    (treesit-node-text name t)))

;;;###autoload
(define-derived-mode plum-ts-mode prog-mode "Plum[ts]"
  "Major mode for editing Plumlang code, using tree-sitter.

\\{plum-ts-mode-map}"
  :group 'plum
  :syntax-table plum-mode-syntax-table
  (plum--setup-common)
  (when (treesit-ready-p 'plum)
    (treesit-parser-create 'plum)
    (setq-local treesit-font-lock-settings
                (append plum-ts-mode--font-lock-settings
                        (and (plum-ts-mode--grammar-has-raw-strings-p)
                             plum-ts-mode--raw-string-font-lock-settings)
                        (and (plum-ts-mode--grammar-has-step-p)
                             plum-ts-mode--step-font-lock-settings)
                        (and (plum-ts-mode--grammar-has-tuples-p)
                             plum-ts-mode--tuple-font-lock-settings)))
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (builtin constant escape-sequence number)
                  (bracket delimiter function operator property variable)))
    (setq-local treesit-simple-indent-rules plum-ts-mode--indent-rules)
    (setq-local treesit-defun-type-regexp
                (rx bos (or "function_declaration" "method_declaration"
                            "tree_declaration" "trait_declaration"
                            "kind_declaration")
                    eos))
    (setq-local treesit-defun-name-function #'plum-ts-mode--defun-name)
    (setq-local treesit-simple-imenu-settings
                '(("Branch" "\\`function_declaration\\'" nil nil)
                  ("Method" "\\`method_declaration\\'" nil nil)
                  ("Tree" "\\`tree_declaration\\'" nil nil)
                  ("Trait" "\\`trait_declaration\\'" nil nil)
                  ("Kind" "\\`kind_declaration\\'" nil nil)))
    (treesit-major-mode-setup)))

(set-keymap-parent plum-ts-mode-map plum-mode-map)

(provide 'plum-ts-mode)
;;; plum-ts-mode.el ends here
