;; -*- lexical-binding: t; -*-
(use-package smartparens
  :diminish smartparens-mode
  
  :init
  (progn
    (require 'smartparens-config)
    (smartparens-global-mode t)

    ;; Highlight matching pairs
    (show-smartparens-global-mode t)

    ;; Respect autoskip of closing characters even if the cursor moves backwards
    (setq sp-cancel-autoskip-on-backward-movement nil)

    ;; Strict mode
    (add-hook 'emacs-lisp-mode-hook 'smartparens-strict-mode)    
    (add-hook 'cider-repl-mode-hook 'smartparens-strict-mode)
    (add-hook 'clojure-mode-hook    'smartparens-strict-mode)
    (add-hook 'racket-mode-hook     'smartparens-strict-mode)

    ;; Currently experimenting with smartparens for other modes
    (setq sbw/smartparens-block-based-modes :use-smartparens)
    (if (eq sbw/smartparens-block-based-modes :use-smartparens)
        (progn
         
          (sp-with-modes '(groovy-mode)
            (sp-local-pair "{" nil :post-handlers '(("||\n[i]" "RET"))))          
      ))
    
    (if (eq sbw/smartparens-block-based-modes :use-electric-pair)
        (progn
          (defun sbw/smartparens-disable-electric-pair-mode ()
            (make-variable-buffer-local 'electric-pair-mode)
            (electric-pair-mode 0))
          (add-hook 'cider-repl-mode-hook 'sbw/smartparens-disable-electric-pair-mode)
          (add-hook 'clojure-mode-hook    'sbw/smartparens-disable-electric-pair-mode)
          (add-hook 'emacs-lisp-mode-hook 'sbw/smartparens-disable-electric-pair-mode))))

  :config
  (progn
    ;; Keybindings

    (define-key smartparens-mode-map (kbd "C-]")          'sp-select-next-thing-exchange)

    (define-key smartparens-mode-map (kbd "<delete>")          'sp-delete-char)
    (define-key smartparens-mode-map (kbd "C-<right>")         'sp-forward-slurp-sexp)
    (define-key smartparens-mode-map (kbd "C-<left>")          'sp-forward-barf-sexp)
    (define-key smartparens-mode-map (kbd "C-S-<right>")       'sp-backward-barf-sexp)
    (define-key smartparens-mode-map (kbd "C-S-<left>")        'sp-backward-slurp-sexp)
    (define-key smartparens-mode-map (kbd "M-p")               'sp-split-sexp)
    (define-key smartparens-mode-map (kbd "M-S-p")             'sp-join-sexp)
    (define-key smartparens-mode-map (kbd "M-<delete>")       'sp-unwrap-sexp)
    (define-key smartparens-mode-map (kbd "M-<backspace>")    'sp-backward-unwrap-sexp)
    ))

(provide 'sbw-configure-smartparens)

