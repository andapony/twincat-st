EMACS ?= emacs

SOURCES := $(wildcard twincat-st*.el)
TESTS := $(wildcard test/twincat-st*-test.el)

.PHONY: check compile test

# Byte-compile cleanly, then ERT over the hand-written fixtures (and
# the corpus too wherever TWINCAT_ST_CORPUS names it).
check: compile test

# emacs.d's user-lisp/ compiles the package at startup, so a warning
# here is a warning there.  The .elc files are not kept.
compile:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SOURCES)
	rm -f $(SOURCES:.el=.elc)

test:
	$(EMACS) -Q --batch -L . $(addprefix -l ,$(TESTS)) -f ert-run-tests-batch-and-exit
