# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia (avit-io/sinopia): a clone beside this one, or SINOPIA=… its lisp/.
SINOPIA ?= ../sinopia/lisp
# Cartone (avit-io/cartone): a clone beside this one, or CARTONE=… its lisp/.
CARTONE ?= ../cartone/lisp
# Ocra (avit-io/ocra): a clone beside this one, or OCRA=… its lisp/.
OCRA    ?= ../ocra/lisp

LOAD = -L $(SINOPIA) -L $(CARTONE) -L lisp -L examples

.PHONY: test compile libro site

# The laws, as tests of ERT; and the book, that it is current.
test:
	$(EMACS) --batch -Q $(LOAD) -l test/cretto-test.el -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q $(LOAD) --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el examples/*.el
	rm -f lisp/*.elc examples/*.elc

# The book (libro/*.org): every example evaluated again, and what Emacs answers written under
# it. The test cretto-libro-is-current checks it stays so.
libro:
	$(EMACS) --batch -Q $(LOAD) -l tools/libro.el -f cretto-libro-update

# The site, in _build/cretto: the book, a page a chapter, as Ocra writes a folder of Org.
site:
	$(EMACS) --batch -Q -L $(OCRA) -l ocra-libro -f ocra-libro-batch libro _build/cretto
	@echo "Open _build/cretto/index.html"
