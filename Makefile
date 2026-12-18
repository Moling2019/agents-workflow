EMACS ?= emacs
PYTHON ?= python3
ELPA_DIR := $(HOME)/.emacs.d/elpa

# Discover dependency directories (works with any version suffix)
LOAD_PATH := -L . -L test \
	$(patsubst %,-L %,$(wildcard $(ELPA_DIR)/claude-code*)) \
	$(patsubst %,-L %,$(wildcard $(ELPA_DIR)/all-the-icons-*)) \
	$(patsubst %,-L %,$(wildcard $(ELPA_DIR)/nerd-icons-*))

PACKAGES := agents-workflow.el claude-dashboard.el codex-cli.el \
	omp-cli.el databricks-runs.el metaflow-runs.el jira-board.el slack-monitor.el github-prs.el

TEST_FILES := $(wildcard test/*-tests.el)

.PHONY: all test compile checkdoc clean

all: checkdoc compile test

test:
	$(PYTHON) -m unittest discover -s test -p 'test_*.py'
	$(EMACS) --batch $(LOAD_PATH) -l ert \
	  $(addprefix -l ,$(TEST_FILES)) \
	  -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) --batch $(LOAD_PATH) \
	  --eval "(setq byte-compile-error-on-warn t)" \
	  -f batch-byte-compile $(PACKAGES)

checkdoc:
	$(EMACS) --batch $(LOAD_PATH) \
	  --eval "(require 'checkdoc)" \
	  --eval "(setq sentence-end-double-space nil)" \
	  $(foreach f,$(PACKAGES),--eval "(checkdoc-file \"$(f)\")")

clean:
	rm -f *.elc test/*.elc
