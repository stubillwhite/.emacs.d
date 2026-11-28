# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

Personal Emacs configuration (macOS primary; Linux and Cygwin supported via `sbw/is-darwin?` etc. in `lisp/sbw-common-config.el`). Everything custom is prefixed `sbw/` (functions) or `sbw-` (files/features). Meant to be loaded through chemacs2 profiles.

## Commands

Run `make help` for the list. Targets use the macOS Emacs binary by default; override with `EMACS=...`.

```bash
make test                          # all ERT tests, headless (~1s)
make test-single TEST_PATTERN=foo  # tests whose name matches the regexp
make check                         # byte-compile + checkdoc, fails on findings not in lint-baseline.txt
make check-baseline                # rewrite lint-baseline.txt after fixing warnings
make build                         # test + check
```

Interactively: `M-x ert RET t RET`. Loading the whole config (`emacs --batch -l init.el -f ert-run-tests-batch-and-exit`) also works but is slower and installs/configures packages.

- `make test` uses `lisp/test/sbw-test-runner.el`, a lean loader that adds `straight/build/*` to `load-path` and requires everything in `sbw/personal-package-list` except `sbw-bindings` and `sbw-menu` (UI only). It sets `org-directory` to a temp dir and copies the few org settings the report tests depend on (`org-todo-keywords`, `org-use-property-inheritance`, `org-startup-folded`). If a test passes under `init.el` but not under `make test`, a missing org setting in the runner is the likely cause.
- `make check` is a ratchet: `lint-baseline.txt` holds the existing findings (`file: message`, no line numbers). New findings fail, and so do baseline entries that are no longer found, so fix warnings and then run `make check-baseline`. checkdoc runs with `checkdoc-force-docstrings-flag` nil, so missing docstrings are not flagged.
- Some tests are `:expected-result :failed` (`sbw/time-*-needs-implementing` and the `project-status` report test). They count as passing.

## Architecture

### Startup flow (`init.el`)
`init.el` adds `lisp/`, `lisp/test/` and `lisp/themes/` to paths, then: `sbw-common-config` → `sbw-bootstrap` (which also loads `emacs-customisations.el` as `custom-file`) → `sbw-package-list` → `sbw-cosmetics`. It then calls `sbw/bootstrap-init`, `sbw/bootstrap-packages sbw/package-list`, and `sbw/bootstrap-require sbw/personal-package-list`.

### Two package lists in `lisp/sbw-package-list.el`
- `sbw/package-list` — third-party packages as `(:name pkg)` plists, installed by straight.el. `:action :config-only` skips installation.
- `sbw/personal-package-list` — this repo's own `lisp/sbw-*.el` features (and their `-test` files), simply `require`d in order. **A new custom module or test file must be added here or it is never loaded**; order matters because modules `require` each other.
- **A new `lisp/sbw-*.el` module must also be placed in a layer in `sbw/architecture-layers` (`lisp/sbw-architecture.el`)**, or `make test` fails. A module may depend only on modules in lower layers, whether by `require` or by calling their functions.

### Per-package configuration convention
For each package in `sbw/package-list`, the bootstrap loads `lisp/package-config/sbw-configure-<name>.el` if it exists, otherwise just `require`s the package. `cider` is special-cased in `sbw/bootstrap-packages` (installed and configured via an alternate flow). Packages not on MELPA are added directly with `straight-use-package` at the bottom of `init.el`.

### Org workflow (`sbw-org-config.el` and friends)
Org files live in a 3-tier tree under `org-directory`: `workflow/category/project.org` (e.g. `current/work/foo.org`). `sbw-org-config` indexes projects from that path structure; `sbw-org-utils` extracts heading summaries (hash tables); `sbw-org-review` builds reports (completed tasks, clocked time, project status, tagged tasks) from those summaries; `sbw-org-tech-radar` generates a tech radar. `sbw-menu`, `sbw-bindings` and `sbw-countdown` are the UI entry points.

### Small data/utility libraries
`sbw-hash-tables` (`sbw/ht-*` helpers), `sbw-multimethods`, `sbw-value-eq`, `sbw-time`, `sbw-utils`. Code leans on `dash`, `s`, `f`, `ht`; `lexical-let` and `cl` are used in places.

### Tests
`lisp/test/sbw-<module>-test.el`. Report tests are golden-file based: fixtures live in `lisp/test/<module>-test/` as `*-input.org` and `*-expected.txt`, located via `sbw/lisp-path`.

## Gotchas
- `straight/repos`, `straight/build`, `elpa/`, caches and `recentf` are gitignored; `.codegraph/`, `projects`, `transient/`, `games/` are untracked local state.
- `README.md` holds macOS install notes (Emacs for Mac OSX build, rebinding Ctrl-Cmd-Q) and a TODO list (e.g. migrate to elpaca).

## Refactor in progress
- See `REFACTOR.md` for the plan, progress and gotchas. Run `command make verify` (tests, lint, behaviour snapshot) before every commit; one small green step per commit.
