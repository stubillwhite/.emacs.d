;; -*- lexical-binding: t; -*-
(require 'cl)

(defconst sbw/test-runner--root
  (file-name-as-directory
   (expand-file-name "../.." (file-name-directory (or load-file-name buffer-file-name)))))

(defconst sbw/test-runner--ui-only-features '(sbw-bindings sbw-menu))

(setq user-emacs-directory sbw/test-runner--root)
(setq sbw/lisp-path (concat sbw/test-runner--root "lisp"))

(dolist (dir (directory-files (concat sbw/test-runner--root "straight/build") t "^[^.]"))
  (add-to-list 'load-path dir))
(add-to-list 'load-path sbw/lisp-path)
(add-to-list 'load-path (concat sbw/lisp-path "/test"))

(require 'sbw-common-config)
(require 'sbw-package-list)

(setq org-directory (make-temp-file "sbw-test-org" t))
(setq org-use-property-inheritance t)
(setq org-startup-folded 'content)
(setq org-todo-keywords
      '((sequence "TODO(t)" "STARTED(s)" "BLOCKED(b)" "POSTPONED(p)" "|" "DONE(d!)" "CANCELLED(c)")))

(dolist (feature (seq-difference sbw/personal-package-list sbw/test-runner--ui-only-features))
  (require feature))
