# Constants
# ==============================================================================

COLOR_BLUE=\033[0;34m
COLOR_NONE=\033[0m

EMACS?=/Applications/Emacs.app/Contents/MacOS/Emacs

EMACS_BATCH=$(EMACS) --batch -Q

TEST_RUNNER=lisp/test/sbw-test-runner.el
LINT_RUNNER=lisp/test/sbw-lint-runner.el

SNAPSHOT_RUNNER=lisp/test/sbw-snapshot-runner.el
SNAPSHOT_GOLDEN=$(CURDIR)/snapshot/golden.txt

TEST_PATTERN=sbw/

define run_snapshot_in_sandbox
sandbox=$$(mktemp -d) && \
rsync -aq --no-specials --exclude .git --exclude .codegraph --exclude elpa/gnupg ./ $$sandbox/ && \
( cd $$sandbox && SBW_SNAPSHOT_SANDBOX=1 $(EMACS_BATCH) -l $(SNAPSHOT_RUNNER) \
    --eval "(sbw/snapshot-runner-write \"$(1)\")" > $$sandbox.log 2>&1 \
  || { cat $$sandbox.log; rm -rf $$sandbox $$sandbox.log; exit 1; } ) ; \
rm -rf $$sandbox $$sandbox.log
endef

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

# Snapshot
# ======================================

.PHONY: snapshot-update
snapshot-update: ## Rewrite snapshot/golden.txt from a throwaway copy of the config
	@echo 'Rewriting behaviour snapshot'
	@mkdir -p snapshot
	@$(call run_snapshot_in_sandbox,$(SNAPSHOT_GOLDEN))
	@echo

.PHONY: snapshot-check
snapshot-check: ## Fail if the loaded config differs from snapshot/golden.txt
	@echo 'Checking behaviour snapshot'
	@actual=$$(mktemp) && \
	$(call run_snapshot_in_sandbox,$$actual) ; \
	diff -a -u $(SNAPSHOT_GOLDEN) $$actual > $$actual.diff \
	  && { echo 'Snapshot OK'; rm -f $$actual $$actual.diff; } \
	  || { head -60 $$actual.diff; rm -f $$actual $$actual.diff; echo 'Snapshot differs'; exit 1; }
	@echo

# Building
# ======================================

.PHONY: build
build: test check ## Test and check the code

.PHONY: verify
verify: build snapshot-check ## Build, then check the behaviour snapshot
