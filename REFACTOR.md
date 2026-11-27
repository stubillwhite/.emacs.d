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

- Several files use CRLF line endings (`init.el`, `lisp/sbw-menu.el`, `lisp/sbw-bindings.el`). Edit them byte-safely and check `git diff --stat` before committing; a whole-file diff means line endings were converted.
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

Phase 3, characterization tests for untested logic
- [ ] utils/misc text functions, org-config pure helpers, org-tech-radar transforms, countdown formatting, org-review predicates; register new test files in `sbw/personal-package-list`

Phase 4, structure
- [ ] Lazy load-time effects (`sbw-org-config.el:66` filesystem scan, `sbw-org-review.el:9` setq)
- [ ] Split I/O from logic (tech-radar, org-config agenda macros, bindings/misc UI)
- [ ] Architecture test with a layer map
- [ ] Ratchet lint baseline down

Phase 5, bootstrap
- [ ] Replace `eval` forms and the cider special case in `sbw-bootstrap.el`; update straight bootstrap snippet; use built-in `use-package`; keep `straight/versions` pinned; headless smoke test of `init.el`

## Survey findings (for reference)

- Emacs 29.4, straight.el, chemacs2. 19 `sbw-*` modules, about 40 package-config files, 97 ERT tests (4 expected failures), lint baseline of about 360 findings.
- Worst offenders: `sbw/org-config-prioritised-tasks` (about 113-line macro), `sbw-bindings.el` transparency/precedence code, `sbw-misc.el` `auto-read-only-maybe`, tech-radar I/O mixed with logic and a hardcoded `~/Dev` path.
- Untested: org-config, countdown, misc, bootstrap, cosmetics, all package configs.
