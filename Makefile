EMACS ?= emacs
BATCH = $(EMACS) -Q --batch --eval '(package-activate-all)' -L . -L test

ELC = egent.elc egent-acp.elc egent-claude.elc egent-t3.elc
TESTS ?= test/egent-tests.el test/egent-t3-tests.el test/egent-claude-tests.el

all: $(ELC)

%.elc: %.el
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

egent-acp.elc egent-claude.elc egent-t3.elc: egent.elc


test: $(ELC)
	$(BATCH) $(addprefix -l ,$(TESTS)) -f ert-run-tests-batch-and-exit

clean:
	rm -f $(ELC)

.PHONY: all test clean
