EMACS ?= emacs
BATCH = $(EMACS) -Q --batch --eval '(package-activate-all)' -L . -L test

ELC = egent.elc egent-acp.elc egent-t3.elc

all: $(ELC)

%.elc: %.el
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

egent-acp.elc egent-t3.elc: egent.elc


check: $(ELC)
	$(BATCH) -l test/egent-tests.el -l test/egent-t3-tests.el -f ert-run-tests-batch-and-exit

clean:
	rm -f $(ELC)

.PHONY: all check clean
