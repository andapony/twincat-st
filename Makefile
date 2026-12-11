EMACS ?= emacs

TESTS := $(wildcard test/twincat-st*-test.el)

.PHONY: check

# ERT over the hand-written fixtures; the corpus too wherever
# TWINCAT_ST_CORPUS names it.
check:
	$(EMACS) -Q --batch -L . $(addprefix -l ,$(TESTS)) -f ert-run-tests-batch-and-exit
