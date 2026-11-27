;; -*- lexical-binding: t; -*-
(use-package nameless

  :init
  (progn
    (add-hook 'emacs-lisp-mode-hook #'nameless-mode)))

(provide 'sbw-configure-nameless)
