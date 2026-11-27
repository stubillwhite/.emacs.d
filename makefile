# Constants
# ==============================================================================

COLOR_BLUE=\033[0;34m
COLOR_NONE=\033[0m

EMACS?=/Applications/Emacs.app/Contents/MacOS/Emacs

EMACS_BATCH=$(EMACS) --batch -Q

TEST_RUNNER=lisp/test/sbw-test-runner.el
LINT_RUNNER=lisp/test/sbw-lint-runner.el

TEST_PATTERN=sbw/

# Targets
# ==============================================================================

# Help
# ======================================

help:
	@grep -E '^[0-9a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) \
		| sort \
		| awk 'BEGIN {FS = ":.*?## "}; {printf "$(COLOR_BLUE)%s|$(COLOR_NONE)%s\n", $$1, $$2}' \
		| column -t -s '|'

# Testing
# ======================================

.PHONY: test
test: ## Run the tests
	@echo 'Running tests'
	@$(EMACS_BATCH) -l $(TEST_RUNNER) -f ert-run-tests-batch-and-exit
	@echo

.PHONY: test-single
test-single: ## Run the tests matching a regexp (use TEST_PATTERN=foo to specify the pattern)
	@echo 'Running tests matching $(TEST_PATTERN)'
	@$(EMACS_BATCH) -l $(TEST_RUNNER) --eval '(ert-run-tests-batch-and-exit "$(TEST_PATTERN)")'
	@echo

# Checking
# ======================================

.PHONY: check
check: ## Check the code, failing on any lint finding not in lint-baseline.txt
	@echo 'Running byte-compile and checkdoc against the baseline'
	@$(EMACS_BATCH) -l $(LINT_RUNNER) --eval '(sbw/lint-runner-check)' 2>/dev/null
	@echo

.PHONY: check-baseline
check-baseline: ## Rewrite lint-baseline.txt from the current findings
	@echo 'Rewriting lint baseline'
	@$(EMACS_BATCH) -l $(LINT_RUNNER) --eval '(sbw/lint-runner-update-baseline)' 2>/dev/null
	@echo

# Building
# ======================================

.PHONY: build
build: test check ## Test and check the code
