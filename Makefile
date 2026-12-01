EMACS ?= emacs
SELECTOR ?= t

SRCS := $(wildcard chirp*.el)
TEST_FILES := \
	test/chirp-actions-test.el \
	test/chirp-backend-test.el \
	test/chirp-media-test.el \
	test/chirp-notifications-test.el \
	test/chirp-profile-test.el \
	test/chirp-render-test.el \
	test/chirp-thread-test.el \
	test/chirp-timeline-test.el

BATCH := $(EMACS) -Q -batch --eval '(setq load-prefer-newer t)' -L .

.PHONY: all check compile checkdoc package-lint test clean

all: check

check: compile checkdoc test
	@if git rev-parse --is-inside-work-tree >/dev/null 2>&1; then git diff --check; fi

compile:
	@$(BATCH) --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(SRCS) test/*.el
	@rm -f *.elc test/*.elc

checkdoc:
	@$(BATCH) --eval '(progn \
		(require (quote checkdoc)) \
		(let ((failed nil)) \
		  (dolist (file command-line-args-left) \
		    (with-current-buffer (get-buffer-create "*Warnings*") (erase-buffer)) \
		    (checkdoc-file file) \
		    (with-current-buffer "*Warnings*" \
		      (when (> (buffer-size) 0) \
		        (princ (buffer-string)) \
		        (setq failed t)))) \
		  (setq command-line-args-left nil) \
		  (when failed (kill-emacs 1))))' $(SRCS)

package-lint:
	@$(BATCH) --eval "(progn \
		(package-initialize) \
		(require 'package-lint) \
		(setq package-lint-main-file \"chirp.el\"))" \
		-f package-lint-batch-and-exit $(SRCS)

test:
	@$(BATCH) --eval '(setq native-comp-enable-subr-trampolines nil)' \
		-l ert $(patsubst %,-l %,$(TEST_FILES)) \
		--eval '(ert-run-tests-batch-and-exit (quote $(SELECTOR)))'

clean:
	@rm -f *.elc test/*.elc
