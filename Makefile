EMACS ?= emacs
# Where the tests look for (and `make grammar` puts) libtree-sitter-plum.
GRAMMAR_DIR ?= $(CURDIR)/.grammar
BATCH = $(EMACS) -Q --batch -L . \
	--eval "(setq treesit-extra-load-path (list \"$(GRAMMAR_DIR)\"))"

ELS = plum-mode.el plum-ts-mode.el

.PHONY: all compile lint test grammar clean

all: compile lint test

compile:
	$(BATCH) --eval "(setq byte-compile-error-on-warn t)" -f batch-byte-compile $(ELS)

# Needs package-lint, installed from MELPA or on the load path:
#   make lint EMACS="emacs -L /path/to/package-lint"
lint:
	$(BATCH) -l test/lint.el

grammar:
	$(BATCH) -l plum-ts-mode \
		--eval "(treesit-install-language-grammar 'plum \"$(GRAMMAR_DIR)\")"

test:
	$(BATCH) -l test/plum-mode-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
