EMACS ?= emacs
HYDRA_DIR ?= $(firstword $(wildcard $(HOME)/.emacs.d/elpa/hydra-*/) $(wildcard $(HOME)/.config/emacs/elpa/hydra-*/))
LV_DIR ?= $(firstword $(wildcard $(HOME)/.emacs.d/elpa/lv-*/) $(wildcard $(HOME)/.config/emacs/elpa/lv-*/))

LOADPATH = -L . $(if $(HYDRA_DIR),-L $(HYDRA_DIR)) $(if $(LV_DIR),-L $(LV_DIR))
SRCS = $(filter-out $(if $(HYDRA_DIR),,ecc-hydra.el),$(wildcard ecc*.el))

.PHONY: all compile test clean

all: compile test

compile:
	$(EMACS) -Q --batch $(LOADPATH) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRCS)

test:
	$(EMACS) -Q --batch $(LOADPATH) -L test \
	  -l test/ecc-test.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
