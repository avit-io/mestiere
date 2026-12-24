# Commands for working on the repository without Nix. With Nix: `nix flake check`.
#
#   make          the compilation without warnings, and the tests
#   make laws     lisp/mestiere-laws.el, from the claims of docs/design.org
#   make site     the site, in _build/mestiere

EMACS      ?= emacs
# Each is a clone beside this one, or its folder: avit-io/sinopia, avit-io/ocra, and
# avit-io/capitolato, with avit-io/bottega beside it, or BOTTEGA=… its folder.
SINOPIA    ?= ../sinopia
OCRA       ?= ../ocra
CAPITOLATO ?= ../capitolato

.PHONY: all compile test laws site
all: compile test

# No warning is let through, and what is written is in the good parts.
compile:
	$(EMACS) --batch -Q -L $(SINOPIA)/lisp -L lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el campione/*.el; \
	  status=$$?; rm -f lisp/*.elc campione/*.elc; exit $$status
	$(EMACS) --batch -Q -l $(SINOPIA)/tools/good-parts.el --eval \
	  '(let ((found (seq-mapcat (function sinopia-good-parts-check-file) command-line-args-left))) (princ (string-join found "\n")) (kill-emacs (if found 1 0)))' \
	  lisp/*.el campione/*.el

test:
	$(EMACS) --batch -Q -L $(SINOPIA)/lisp -L lisp -L campione -L test \
	  $(patsubst %,-l %,$(wildcard test/*-test.el)) -f ert-run-tests-batch-and-exit

laws:
	$(CAPITOLATO)/bin/capitolato-elisp docs/design.org mestiere-laws mestiere-law > _laws.el
	mv _laws.el lisp/mestiere-laws.el

site:
	$(EMACS) --batch -Q -L $(OCRA)/lisp -l ocra-libro -f ocra-libro-batch sito _build/mestiere
	@echo "Open _build/mestiere/index.html"
