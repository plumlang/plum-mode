# plum-mode

Emacs support for [Plumlang](https://plum.elixpo.com): `.plum` files get
highlighting, indentation, formatting with `plum fmt`, and the `plum lsp`
language server through Eglot (built into Emacs 29 and later) or lsp-mode.

Two major modes are included:

| Mode | Needs | Highlighting and indentation from |
|---|---|---|
| `plum-mode` | Emacs 29.1+ | regular expressions and the syntax table |
| `plum-ts-mode` | Emacs 29.1+ built with tree-sitter, and the [tree-sitter-plum](https://github.com/plumlang/tree-sitter-plum) grammar | the syntax tree |

Both modes highlight nested `#[ ... ]#` block comments, `##` doc comments,
strings with `{interpolation}` (including strings inside interpolations,
and a `{width}` or `{precision}` nested in a format, as in
`"{x:>{w}.{p}f}"`), `"""` strings, and raw strings `r"..."` and
`r"""..."""`, which have no escapes and no interpolations. `step` is a
keyword after a range (`99..=0 step -1`) and a name elsewhere; in
`plum-ts-mode` that needs a tree-sitter-plum newer than 1.0.2. The names
a tuple is taken apart into, `plant (q, r) = ...` and `root (LOW, HIGH) =
...`, are declared like the name after `plant` or `root` (in
`plum-ts-mode` with a tree-sitter-plum that has tuples), and a tuple's
item by number is a number: `nested.0.1` is two items, not a float.

## Install

You need the `plum` binary on your `PATH` for formatting, running and the
language server. See [the install guide](https://plum.elixpo.com).

### From MELPA

Once the package is on [MELPA](https://melpa.org) (`M-x package-install
RET plum-mode`), with `use-package`:

```elisp
(use-package plum-mode
  :ensure t
  :hook ((plum-mode . eglot-ensure)
         (plum-mode . plum-format-on-save-mode)))
```

### From this repository

Emacs 30 and later:

```elisp
(use-package plum-mode
  :vc (:url "https://github.com/plumlang/plum-mode" :rev :newest)
  :hook (plum-mode . eglot-ensure))
```

Emacs 29: `M-x package-vc-install RET https://github.com/plumlang/plum-mode`.
Or clone it and add the directory to `load-path`, then `(require 'plum-mode)`.

## Use

Opening a `.plum` file starts `plum-mode`.

| Key | Command | |
|---|---|---|
| `C-c C-f` | `plum-format-buffer` | format with `plum fmt --stdin`; on syntax errors the buffer is left alone and the errors are shown in `*plum fmt*` |
| `C-c C-r` | `plum-run` | `plum run` the file in a compilation buffer |
| `C-c C-c` | `plum-check` | `plum check` the file: every error, without running |

`plum-format-on-save-mode` formats before every save. With Eglot, you can
also format through the language server: `M-x eglot-format-buffer`.

### The language server

`plum-mode` registers `plum lsp` with Eglot, so `M-x eglot` in a Plumlang
buffer starts it (`eglot-ensure` in the mode hook does this for every
file). It gives diagnostics, hover, go to definition, references, rename,
completion, formatting and semantic tokens; see
[the language server guide](https://github.com/plumlang/plumlang/blob/main/docs/lsp.md).

If lsp-mode is installed, the server is registered there as well: `M-x lsp`.

### plum-ts-mode

Install the grammar once (it needs `git` and a C compiler):

```
M-x plum-ts-mode-install-grammar
```

then use `plum-ts-mode` for `.plum` files:

```elisp
(add-to-list 'major-mode-remap-alist '(plum-mode . plum-ts-mode))
```

Raw strings need a tree-sitter-plum with the `raw_string` node (newer
than 1.0.2); with an older grammar the rest works as before.

The grammar is built for tree-sitter ABI 15, which needs an Emacs linked
against libtree-sitter 0.25 or later. Check with
`M-: (treesit-library-abi-version)`: it must return 15.

`plum-ts-mode` has the four usual levels of highlighting
(`treesit-font-lock-level`, 3 by default; 4 adds function calls,
properties, operators and variables), Imenu, and defun navigation
(`C-M-a`, `C-M-e`).

## Customize

`M-x customize-group RET plum`:

| Option | Default | |
|---|---|---|
| `plum-command` | `"plum"` | the `plum` binary, if it isn't on `exec-path` |
| `plum-indent-offset` | `4` | columns per indentation level (what `plum fmt` uses) |
| `plum-ts-mode-indent-offset` | `plum-indent-offset` | the same, for `plum-ts-mode` |

## Develop

```
make compile   # byte-compile, warnings are errors
make lint      # package-lint and checkdoc (needs package-lint)
make grammar   # build tree-sitter-plum into .grammar/ (GRAMMAR_REVISION=main for its main branch)
make test      # ERT tests; those needing plum or the grammar are skipped without them
```

`test/sample.plum` is the shared highlighting sample from
[plumlang/plumlang](https://github.com/plumlang/plumlang/tree/main/tests/highlight).

## License

Apache-2.0; see [LICENSE](LICENSE) and [NOTICE](NOTICE), which reserves
the Plumlang name and marks.
