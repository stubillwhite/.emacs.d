;; -*- lexical-binding: t; -*-
(use-package yasnippet
  :diminish yas-minor-mode

  :init
  (progn
    (yas-global-mode)

    (defun sbw-test-yasnippet ()
      (interactive)
      (yas-expand-snippet (yas-lookup-snippet "theatre:")))
    
    )

  :config
  (progn
    (yas-reload-all)))

(provide 'sbw-configure-yasnippet)

