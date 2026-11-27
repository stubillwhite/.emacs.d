;; -*- lexical-binding: t; -*-
(use-package diminish
  :config
  (progn
    (with-eval-after-load 'org-indent (diminish 'org-indent-mode))
    (with-eval-after-load 'mw-thesaurus (diminish 'mw-thesaurus-mode))
    (with-eval-after-load 'auto-revert (diminish 'auto-revert-mode))
    ))

(provide 'sbw-configure-diminish)
