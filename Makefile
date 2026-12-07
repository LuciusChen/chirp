EMACS ?= emacs
SELECTOR ?= t

SRCS := $(filter-out chirp-autoloads.el chirp-pkg.el,$(sort $(wildcard chirp*.el)))
TEST_FILES := $(sort $(wildcard test/*-test.el))

BATCH := $(EMACS) -Q -batch --eval '(progn (package-initialize) (setq load-prefer-newer t))' -L .

.PHONY: all check compile checkdoc package-lint test clean

all: check

check: compile checkdoc test
	@if git rev-parse --is-inside-work-tree >/dev/null 2>&1; then git diff --check; fi

compile:
	@status=0; \
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(SRCS) test/*.el || status=$$?; \
	rm -f *.elc test/*.elc; \
	exit $$status

checkdoc:
	@$(BATCH) --eval '(progn (require (quote checkdoc)) (let ((failed nil)) (dolist (file command-line-args-left) (with-current-buffer (get-buffer-create "*Warnings*") (erase-buffer)) (checkdoc-file file) (with-current-buffer "*Warnings*" (when (> (buffer-size) 0) (princ (buffer-string)) (setq failed t)))) (setq command-line-args-left nil) (when failed (kill-emacs 1))))' $(SRCS)

package-lint:
	@$(BATCH) --eval '(add-to-list (quote package-archives) (cons "melpa" "https://melpa.org/packages/") t)' \
		--eval '(progn (require (quote package-lint)) (setq package-lint-main-file "chirp.el"))' -f package-lint-batch-and-exit $(SRCS)

test:
	@$(BATCH) --eval '(setq native-comp-enable-subr-trampolines nil)' \
		-l ert $(patsubst %,-l %,$(TEST_FILES)) \
		--eval '(ert-run-tests-batch-and-exit (quote $(SELECTOR)))'

clean:
	@rm -f *.elc test/*.elc

.PHONY: gui-smoke
gui-smoke:
	@$(EMACS) -Q -L . -l test/chirp-thread-test.el -l tools/gui-smoke.el --eval "(add-hook 'window-setup-hook (lambda () (run-at-time 0.1 nil #'chirp-run-gui-smoke)))"
