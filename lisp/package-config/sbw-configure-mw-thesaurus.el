;; -*- lexical-binding: t; -*-
(use-package mw-thesaurus
  :init
  (progn
    )

  :config
  (progn
    (advice-add 'mw-thesaurus-lookup-at-point :around #'sbw/cosmetics-ensure-vertical-split-advice)

    (define-key mw-thesaurus-mode-map (kbd "q") 'delete-window)

    ;; TODO: Occasionally results in other buffers becoming read-only
    (defun sbw/open-thesaurus ()
      (interactive)
      (let ((curr-window (selected-window)))
        (mw-thesaurus-lookup-at-point (point))
        (sbw/open-and-switch-to-window mw-thesaurus-buffer-name)
        (select-window curr-window)))

    )

  :bind
  ("<f5>" . sbw/open-thesaurus))



