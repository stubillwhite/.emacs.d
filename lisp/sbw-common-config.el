;;; sbw-common-config.el --- Common configuration and platform predicates  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;; Common configration

(defun sbw/is-windows? ()
  "Return truthy if running on windows."
  (or (eq system-type 'windows-nt) (eq system-type 'cygwin)))

(defun sbw/is-linux? ()
  "Return truthy if running on Linux."
  (eq system-type 'gnu/linux))

(defun sbw/is-darwin? ()
  "Return truthy if running on Darwin."
  (eq system-type 'darwin))

(defvar sbw/frame-title-format "emacs [%b]")

(defun sbw/dropbox-subfolder (path)
  (let* ((dropbox-folder (cond
                          ((sbw/is-linux?)   "~/Dropbox")
                          ((sbw/is-windows?) "/cygdrive/c/Users/IBM_ADMIN/Dropbox")
                          ((sbw/is-darwin?)  "~/dev/my-stuff"))))
    (concat dropbox-folder "/" path)))

(provide 'sbw-common-config)
;;; sbw-common-config.el ends here
