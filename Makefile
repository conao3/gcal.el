## Makefile

all:

PACKAGE_NAME := gcal

EMACS        ?= emacs
ELISP         = $(PACKAGE_NAME).el $(PACKAGE_NAME)-org.el
BATCH_EMACS   = $(EMACS) -Q --batch -L .

##################################################

.PHONY: all help build test lint clean

all: help

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Show this help)
	$(info   - make build    # Compile Elisp files)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info   - make lint     # Lint Elisp files)
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )

##############################

build:
	$(BATCH_EMACS) -f batch-byte-compile $(ELISP)

lint:
	$(BATCH_EMACS) --eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(ELISP) $(PACKAGE_NAME)-tests.el

test: build
	$(BATCH_EMACS) -l $(PACKAGE_NAME)-tests.el -f ert-run-tests-batch-and-exit

clean:
	$(RM) $(ELISP:.el=.elc) $(PACKAGE_NAME)-tests.elc
