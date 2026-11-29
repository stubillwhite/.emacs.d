# Config refactor: plan and progress

Goal: tidy and modernise this config under the bonnet with NO change to how it feels to use. Strict TDD, one small green step per commit, `make verify` green at every commit.

Branch: `refactor/phase-0-snapshot` (not yet merged to `main`).

## Safety net (read this first)

- `make verify` = tests + lint ratchet + behaviour snapshot. Run it before every commit.
- `make snapshot-check` loads the full `init.el` headlessly in a throwaway copy of the repo (network, `server-start` and straight clone/fetch/pull blocked) and diffs keymaps, hooks, customised variables, minor modes and `auto-mode-alist` against `snapshot/golden.txt`.
- A snapshot diff means behaviour changed. If the change is deliberate, run `make snapshot-update`, review `git diff snapshot/golden.txt` (it should contain exactly the lines you intended), and commit it with the change. Never update the golden file just to make a failing check pass.
- The snapshot covers declared state, not runtime behaviour and not theme faces. Do a manual smoke test (keys, org agenda, magit, cider) at the end of larger phases.
- The snapshot runner refuses to run unless `SBW_SNAPSHOT_SANDBOX` is set, so it cannot be pointed at the live config by accident.

## Decisions

- Keep UX packages (Helm, company, projectile, flycheck, hydra, powerline, key-chord). Package swaps (vertico/consult/corfu/project.el/flymake) are a separate future project.
- Not used any more, safe to remove: dante/Haskell, scala-mode, flymake-vale, org-ai, undo-tree.

## Gotchas

- A fresh `straight/` without the lockfile clones unpinned latest packages and fails on bootstrap (Org 10.0-pre renamed `org-format-latex-options`; which-key conflicts with `helm-descbinds-mode`). To test a bootstrap, restore `straight/versions/default.el` and run `M-x straight-thaw-versions` first. The pinned setup starts without those errors. Phase 5 should decide whether to fix both for unpinned installs.

- The snapshot skips `exec-path` (listed in `sbw/snapshot-runner--volatile-variables`) because it follows the PATH of the invoking shell, so config-owned PATH edits (org, projectile) are not covered.

- All files are LF (13 legacy CRLF files converted in 5ba1703; Windows/Cygwin no longer supported). `.gitattributes` pins `eol=lf`. A whole-file diff now means something converted line endings by accident.
- In the author's zsh, `make`, `diff` and `sed` are broken or aliased. Use `command make`, `command diff`, and avoid BSD-style `sed -i ''`.
- `sbw-misc.el` calls `(server-start)` at load, so `make test` hits a running Emacs server (harmless, failed start).
- New modules and test files must be added to `sbw/personal-package-list`, or they are never loaded.

## Progress

Phase 0, safety net: done
- [x] Pure snapshot renderer `lisp/sbw-snapshot.el` with tests
- [x] Sandboxed runner `lisp/test/sbw-snapshot-runner.el`, `snapshot/golden.txt`, make targets

Phase 1, hygiene: done apart from the optional straight prune
- [x] Remove dead dante and scala-mode package configs
- [x] Remove flymake-vale and org-ai remnants
- [x] Remove `undo-tree-visualize` binding
- [x] Remove stray `(print sbw/lisp-path)` in `init.el`
- [x] Remove `haskell-mode` smartparens ignore entry and Scala theme faces
- [x] Redundant package entries: removed `seq` and `dash-functional`. Kept `flyspell` (has a real config) and `use-package` (used by every config file; revisit in Phase 5)
- [x] Dead first `browse-url-browser-function` setq (`lisp/sbw-org-config.el` around line 442)
- [x] Duplicate `sbw/unfill-paragraph` / `sbw/unfill-region` in `sbw-misc.el` and `sbw-utils.el`: establish which definition wins today, add a test, then dedupe
- [x] About 100 lines of commented-out code (108 removed; prose comments left alone)
- [ ] Optional: prune local `straight/build/flymake-vale`, `straight/repos/flymake-vale` (gitignored; `straight-remove-unused-repos` is the supported way)

Phase 2, API modernisation: done
- [x] `defadvice` to `advice-add`, `eval-after-load` to `with-eval-after-load`, `(first ...)` to `car`
- [x] `lexical-binding: t` cookies on every file (init.el, lisp, package-config, tests)
- [x] `lexical-let` to `let*`; `(require 'cl)` dropped
- Cookie gotchas found: `add-to-list` on a lexical variable (`sbw-utils.el`); variables read dynamically by other code need `(defvar x)` (`bootstrap-version`, `org-refile-history`, `*sbw/mm--registry*` in the multimethod test); hook lambdas print as `(closure (t) ...)` in the snapshot.

Phase 3, characterization tests for untested logic: done (99 to 230 tests)
- [x] CRLF to LF conversion first (13 files), `.gitattributes` pins `eol=lf`
- [x] utils (collect-by, inc/dec, script-dir, edge cases), misc (read-only patterns, text clean-up), org-review (predicates, time maths, naming), tech-radar (transforms, comparator), countdown (fake clock), org-config (helpers against a temp org tree)
- [x] Agenda macros: golden expansions in `lisp/test/org-config-test/agenda-macros-expected.eld` plus a table of every registered `org-agenda-custom-commands` entry (the snapshot does not cover them)
- [x] `sbw/ensure-mode-has-precedence` moved to `sbw-utils.el` (mechanical) so it can be tested headlessly; behaviour pinned
- New test files `sbw-misc-test`, `sbw-countdown-test`, `sbw-org-config-test` are registered in `sbw/personal-package-list`
- Not covered on purpose: `projects-with-flag` (opens real buffers), Windows-only browser branch, I/O in tech-radar and org-review (Phase 4)

Pinned bugs and oddities, NOT fixed (each needs a decision; the pinning test must change with the fix)
- `sbw/ensure-mode-has-precedence` discards the reordered list and, because `assq-delete-all` is destructive, removes a non-head mode's keymap from `minor-mode-map-alist`. Three of four callers pass keymap variable names, not modes, so they do nothing. Confirmed live (live check returned nil; reproduced in the sandbox: the advice splices `sbw-global-mode` out after `diary-lib` loads). Harmless in practice: `sbw-global-mode-map` is created empty and nothing binds keys in it, and the real bindings use `bind-key*`. The whole "Old system" `sbw-global-mode` plus its `load` advice is dead weight; removing it changes the enabled-minor-modes snapshot line, so do it deliberately (Phase 4/5), not as a bug fix.
- FIXED: the sprint report. `sbw/org-review--next-sprint-end-date` only looked 20 sprints past the hardcoded 2023-01-13 base and returned nil after that; because a nil time means "now" in Emacs, the report silently became "the 14 days up to now" rather than erroring. It now computes the sprint arithmetically with no cap (checked identical to the old code over 1669 sample times where the old code worked). Base date and 14-day length are still hardcoded.
- `sbw/org-tech-radar--summary-comparator` signals an error for a state not in `org-todo-keywords-1`.
- `should-be-read-only-p`: the `"*?\log$"` pattern collapses to `*?log$`, so any path ending in `log` (e.g. `catalog`) is read-only.
- `sbw/truncate-string` with width 0 returns a string longer than the width.
- `sbw/org-config-with-selection` returns the config, not the body's value.
- `sbw/org-config-white-prioritised-tasks` is unused and ignores its files argument (emits a literal `(\, files)`); `black-prioritised-tasks` is also unused.
- The "All" agenda commands (`cat`, `caa`) reference `sbw/org-config-all-projects`, which is never defined; no key opens them.
- FIXED: the "Personal tasks" command (`cpt`) used the KD projects (`["current"] ["kd"]`); it now uses `["current"] ["personal"]`. Deliberate behaviour change, agenda commands are not in the snapshot. Note `current/` also has a `personal-old` category that no command uses.
- `sbw/time-as-date-only` and `sbw/time-as-time-only` call `-retain-fields`, and `sbw/time--retain-fields` calls `compose` and `decompose`; none of the three is defined anywhere, so both public functions signal `void-function`. Nothing calls them; only the two `*-needs-implementing` expected-failure tests mention them. They are 3 of the "not known to be defined" lint findings: do NOT hide them with `declare-function`; fix or delete them deliberately.
- `C-j r t` (org map in `sbw-bindings.el`) is bound to `sbw/right-align-tags`, which is defined nowhere (the nearest function is `sbw/org-right-align-tags-in-buffer` in `sbw-configure-org.el`); the key signals `void-function`. Left baselined, not declared. Needs a decision: rebind or delete.
- `sbw/pprint-as-json` (`sbw-utils.el`) calls `json-mode` and `json-mode-map`, but json-mode is not in `sbw/package-list` or the lockfile, so it fails unless installed by hand. Only a commented-out test mentions it. Left baselined, not declared.
- `sbw/org-tech-radar--write-file` creates only one missing directory level (`f-mkdir` here makes just the last component), so an output path with two missing levels signals `file-missing`. Pinned by a test; the real path's parent already exists. Also: `sbw/org-tech-radar-commit` runs git in whatever `default-directory` is current (it only works after generation because `find-file` made the CSV buffer current); fixed in the I/O split by binding `default-directory` to the output file's directory.
- Layering inversion: `sbw-org-config.el` (`:org-domain`) calls `sbw/org-get-property`, which is defined in `package-config/sbw-configure-org.el` inside `with-eval-after-load`. Package-config files are not modules, so the architecture test cannot see it. Left baselined, not declared. Proper fix: move it into `sbw-org-utils.el` behind a characterization test. The 12 other `sbw/` functions defined in `with-eval-after-load` blocks and called from `sbw-bindings.el` are now covered by `declare-function`; they are candidates to become real modules, but moving them risks load-order changes.
- `helm-build-sync-source` (used in `sbw-org-config.el`) is a macro, so `declare-function` does not apply; left baselined. Adding `(require 'helm)` to a low layer was judged not worth it.

Test gotchas: org variables set by code under test (`org-agenda-files`, `org-default-notes-file`, `org-refile-targets`) must be declared special with `(defvar x)` in the test file before being `let`-bound, otherwise the binding is lexical and the global is modified instead. `sbw/ht-create` applies pairs in order, so later duplicates win.

Phase 4, structure
- [x] Load-time effects removed: `sbw/org-report-dir` global setq replaced by `sbw/org-review--report-dir` (evaluated at call time); loading `sbw-org-config` no longer scans the filesystem (it used to scan twice). `init.el` now calls `sbw/org-config-initialise` once after all modules load, so the end state is identical (the snapshot records `org-agenda-files` and `org-default-notes-file`, and fails if that call is removed). Not done: deferring the scan until first use for faster startup; that would be a separate decision.
- [ ] COME BACK TO: `sbw-global-mode` / `sbw-global-mode-map` ("Old system" in `sbw-bindings.el`). The keymap is empty and the mode is dead weight, and its `load` advice `sbw/keys-mode-has-precedence-after-load` splices it out of `minor-mode-map-alist` (see pinned bugs). Decide: delete the mode, its map and the advice; then decide whether the three `sbw/ensure-mode-has-precedence` callers that pass keymap names (cider, flyspell, org-mode minor modes) should be deleted or fixed to pass real modes (that one is a keybinding behaviour change). Needs a deliberate snapshot update (enabled-minor-modes line) and the pinning tests in `sbw-utils-test.el` changed in the same commit.
- [x] Split I/O from logic: tech-radar done in 6 steps. `sbw-org-tech-radar.el` is now a pure core (CSV rows, sort, document; loads without magit, markdown-mode or org); `sbw-org-tech-radar-io.el` (new layer `:org-io`) holds pandoc rendering, file reading and writing, the `defcustom`s for the source and output files, git commit and push, and the browser. The markdown renderer is injected (`:render-markdown`), so core tests need no pandoc. Deliberate changes: the `message` pass-through and `%%` doubling are gone (written file identical); `sbw/org-tech-radar-commit` runs git in the output file's directory instead of the current buffer's. org-review done in 4 commits: one shared `--write-file` for both writers (the `--write-report` writer gained a test), and a pure `--tasks-per-file-report (summaries)` separated from fetching, with tests. No module split (the remaining I/O is one small function), and the `inhibit-message` difference between `generate` and `tasks-per-file` is left as is. Remaining: the org-config agenda macros (macro complexity) and bindings/misc UI (framework glue) are split out of this item and not started.
- [x] Architecture test with a layer map: `lisp/sbw-architecture.el` (map in `sbw/architecture-layers`, pure checker plus edge extraction from symbol usage and `require` lines) and `lisp/test/sbw-architecture-test.el`. Fails on an unplaced module, a stale map entry, a module placed twice, or a dependency on the same or a higher layer. Verified it catches each by breaking the repo deliberately. Needed one prior fix: `sbw-value-eq` called `sbw/inc` from `sbw-utils`, closing a value-eq, utils, hash-tables cycle (now `1+`). Package-config files are not covered yet. Candidate later: `sbw-misc` is global settings plus text helpers and could be split.
- [ ] Ratchet lint baseline down (in progress: 360 to 24). Rewrite with `make check-baseline` only after checking `git diff lint-baseline.txt` has 0 added lines; a docstring edit can introduce a new finding (it did once, for "contains"). Done: imperative-mood docstrings (60). Next batches, safest first:
  - DONE: `(require 'hydra)` in `sbw-bindings.el` removed 99 findings (48 "malformed function" plus 43 free-variable, 6 "called as a function", 2 "not known to be defined" that it had hidden) and revealed 27 that were previously unanalysed: 16 "not known to be defined" (helm-dash, helm-flyspell, multiple-cursors, and five `sbw/` functions defined inside `with-eval-after-load` blocks in package-config files, so they exist at runtime; candidates for `declare-function`) and 11 docstring-format findings in `defhydra` bodies. Do NOT "fix" those 11: hydra docstrings are hint templates whose leading whitespace and layout are what the user sees.
  - DONE: docstring and format-only batches (228 to 88): argument names in caps, first-line sentences, punctuation, symbol quoting, trailing whitespace, and file header, empty `;;; Commentary:` and `;;; Code:` markers and footer on every module (structure lines only, no prose; header names now match file names). Left on purpose: 11 docstring-format findings and 2 trailing-whitespace lines inside `defhydra` bodies in `sbw-bindings.el`,. The 12 interactive functions with no docstring now have one-line docstrings (88 to 76).
  - DONE: `declare-function` batch (76 to 48): third-party functions (multiple-cursors, helm, helm-dash, helm-flyspell, powerline, key-chord, smartparens, org-agenda, flyspell) and nine `sbw/` functions from package-config files in `sbw-bindings.el`, plus `sbw/menu-display` (declared, not required: bindings loads before sbw-menu and a require would pull magit in earlier).
  - DONE: free-variable batch (48 to 38): bare `(defvar x)` for 10 variables (7 ediff/cua/bookmark options, `sbw/cosmetics--saved-window-config`, `*sbw/mm--registry*`, `sbw/menu-common-commands`). None is `let`-bound in code; the bare form (not `(defvar x nil)`) keeps `sbw/cosmetics--saved-window-config` unbound so its `boundp` guard still works. `json-mode-map` stays baselined with the missing json-mode.
  - DONE: unused lexical variables in `sbw/countdown--with-state` (38 to 30): the macro now expands to `(ignore timer display end-time)` before the body, since the three bindings are its interface and each caller uses only some.
  - DONE: obsolete uses (30 to 25 in two commits): `show-all`, `end-of-buffer` (no longer pushes a mark), `org-bracket-link-regexp` (variable alias), `seq-contains`, and `save-excursion`+`set-buffer` in `sbw/org-config-projects-with-flag` (not covered by tests; equivalent by reading). `next-line` became `forward-line` with a test (24). Left: `focus-out-hook` (snapshot change), `define-minor-mode` keywords and the `sbw-modes` defgroup (part of the `sbw-global-mode` cleanup), `sbw/bootstrap--buffer-name` defcustom group.
  - Remaining 24: 12 hydra docstring/whitespace findings in `sbw-bindings.el` (deliberately untouched), 8 pinned "not known to be defined" or missing-package findings (`sbw/right-align-tags`, `-retain-fields`, `compose`, `decompose`, `sbw/org-get-property`, `helm-build-sync-source`, `json-mode`, `json-mode-map`), and 4 that need a decision: `focus-out-hook` (snapshot change), the `sbw-modes` defgroup and `define-minor-mode` keywords (part of the `sbw-global-mode` cleanup), and the `sbw/bootstrap--buffer-name` defcustom group.

Phase 4 checkpoint 2 (tag `refactor-phase-4-checkpoint-2`)
- Done: load-time effects, architecture test, lint ratchet 360 to 24 (0 added lines at every step), I/O split for tech-radar (pure core plus `sbw-org-tech-radar-io`) and org-review (shared writer, pure tasks-per-file report). 272 tests, lint and snapshot green.
- Deliberate behaviour changes this phase: tech-radar no longer echoes the CSV to `*Messages*`; `sbw/org-tech-radar-commit` runs git in the output file's directory; `end-of-buffer` calls replaced by `goto-char`.
- Not done, needs a decision: org-config agenda macros, bindings/misc UI glue, the `sbw-global-mode` cleanup, `focus-out-hook`, and the pinned bugs above. Not exercised against real data: `sbw/org-tech-radar-regenerate-and-open` (stubs and temp dirs only).

Phase 5, bootstrap
- [ ] Replace `eval` forms and the cider special case in `sbw-bootstrap.el`; update straight bootstrap snippet; use built-in `use-package`; keep `straight/versions` pinned; headless smoke test of `init.el`

## Survey findings (for reference)

- Emacs 29.4, straight.el, chemacs2. 19 `sbw-*` modules, about 40 package-config files, 97 ERT tests (4 expected failures), lint baseline of about 360 findings.
- Worst offenders: `sbw/org-config-prioritised-tasks` (about 113-line macro), `sbw-bindings.el` transparency/precedence code, `sbw-misc.el` `auto-read-only-maybe`, tech-radar I/O mixed with logic and a hardcoded `~/Dev` path.
- Untested: org-config, countdown, misc, bootstrap, cosmetics, all package configs.
