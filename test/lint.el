;;; lint.el --- Run package-lint and checkdoc on the package -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Elixpo and the Plumlang contributors
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; emacs -Q --batch -L . -L PATH-TO-PACKAGE-LINT -l test/lint.el
;;
;; Prints every package-lint message and fails on its errors.  Its two
;; warnings about `with-eval-after-load' are expected: that is how the
;; language server is registered with Eglot and lsp-mode without loading
;; either.  Fails on any checkdoc message.

;;; Code:

(require 'package)
(package-initialize)                   ; package-lint may come from ELPA
(require 'package-lint)
(require 'checkdoc)

(defconst plum-lint-files '("plum-mode.el" "plum-ts-mode.el"))

(let ((package-lint-main-file "plum-mode.el")
      (failures 0))
  (dolist (file plum-lint-files)
    (with-current-buffer (find-file-noselect file)
      (dolist (issue (package-lint-buffer))
        (pcase-let ((`(,line ,col ,type ,message) issue))
          (message "%s:%d:%d: %s: %s" file line col type message)
          (when (eq type 'error) (setq failures (1+ failures)))))
      (let ((checkdoc-diagnostic-buffer "*checkdoc*"))
        (checkdoc-current-buffer t)
        (with-current-buffer (get-buffer-create checkdoc-diagnostic-buffer)
          (goto-char (point-min))
          (while (re-search-forward "^.*:[0-9]+: .*$" nil t)
            (message "checkdoc: %s" (match-string 0))
            (setq failures (1+ failures)))
          (let ((inhibit-read-only t)) (erase-buffer))))))
  (message "lint: %d problem(s)" failures)
  (kill-emacs (if (> failures 0) 1 0)))

;;; lint.el ends here
