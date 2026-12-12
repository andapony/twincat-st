EMACS ?= emacs

SOURCES := $(wildcard twincat-st*.el) xae/twincat-st-xae.el
TESTS := $(wildcard test/twincat-st*-test.el)

.PHONY: check compile test xae-check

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

# Proof against XAE itself, on the VM: on demand and before a release,
# never part of `check' or CI.  Configured by TWINCAT_ST_XAE_HOST,
# TWINCAT_ST_XAE_DIR and TWINCAT_ST_XAE_SOLUTION (and optionally
# TWINCAT_ST_XAE_FILES, TWINCAT_ST_XAE_TIMEOUT); see xae/twincat-st-xae.el.
xae-check:
	$(EMACS) -Q --batch -L . -l xae/twincat-st-xae.el -f twincat-st-xae-check
