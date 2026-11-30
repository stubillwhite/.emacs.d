;; -*- lexical-binding: t; -*-
(require 'cl-lib)

(let* ( (user-emacs-directory (file-name-as-directory (make-temp-file "sbw-bootstrap-test-emacs" t)))
        (custom-file nil) )
  (write-region "" nil (concat user-emacs-directory "emacs-customisations.el"))
  (require 'sbw-bootstrap))

(defvar sbw/lisp-path)
(defvar sbw-bootstrap-test--log nil)

(defun sbw-bootstrap-test--package (name &rest properties)
  (append (list :name name) properties))

(defun sbw-bootstrap-test--write-config (lisp-path name)
  (let* ( (config-dir (concat lisp-path "/package-config")) )
    (make-directory config-dir t)
    (write-region "" nil (concat config-dir "/sbw-configure-" (symbol-name name) ".el"))))

(defmacro sbw-bootstrap-test--with-fixture (configured-names &rest body)
  (declare (indent 1))
  `(let* ( (sbw/lisp-path (make-temp-file "sbw-bootstrap-test-lisp" t))
           (sbw-bootstrap-test--log nil)
           (original-require (symbol-function 'require))
           (tracked-features '(alpha beta cider)) )
     (dolist (name ,configured-names)
       (sbw-bootstrap-test--write-config sbw/lisp-path name))
     (cl-letf ( ((symbol-function 'straight-use-package)
                 (lambda (name) (push (list :install name) sbw-bootstrap-test--log)))
                ((symbol-function 'load-file)
                 (lambda (file)
                   (push (list :configure (intern (string-remove-prefix "sbw-configure-" (file-name-sans-extension (file-name-nondirectory file)))))
                         sbw-bootstrap-test--log)))
                ((symbol-function 'require)
                 (lambda (feature &rest args)
                   (if (memq feature tracked-features)
                       (push (list :require feature) sbw-bootstrap-test--log)
                     (apply original-require feature args))))
                ((symbol-function 'message) #'ignore) )
       (unwind-protect
           (progn ,@body)
         (when (get-buffer sbw/bootstrap--buffer-name)
           (kill-buffer sbw/bootstrap--buffer-name))))))

(defun sbw-bootstrap-test--events ()
  (reverse sbw-bootstrap-test--log))

;; sbw/bootstrap--install-if-required

(ert-deftest sbw/bootstrap--install-if-required-given-ordinary-package-then-asks-straight-to-install-it ()
  (sbw-bootstrap-test--with-fixture nil
    (sbw/bootstrap--install-if-required (sbw-bootstrap-test--package 'alpha))
    (should (equal (sbw-bootstrap-test--events) '((:install alpha))))))

(ert-deftest sbw/bootstrap--install-if-required-given-config-only-package-then-does-not-install-it ()
  (sbw-bootstrap-test--with-fixture nil
    (sbw/bootstrap--install-if-required (sbw-bootstrap-test--package 'alpha :action :config-only))
    (should (null (sbw-bootstrap-test--events)))))

;; sbw/bootstrap--configure-if-required

(ert-deftest sbw/bootstrap--configure-if-required-given-config-file-then-loads-it-and-does-not-require-the-package ()
  (sbw-bootstrap-test--with-fixture '(alpha)
    (sbw/bootstrap--configure-if-required (sbw-bootstrap-test--package 'alpha))
    (should (equal (sbw-bootstrap-test--events) '((:configure alpha))))))

(ert-deftest sbw/bootstrap--configure-if-required-given-no-config-file-then-just-requires-the-package ()
  (sbw-bootstrap-test--with-fixture nil
    (sbw/bootstrap--configure-if-required (sbw-bootstrap-test--package 'alpha))
    (should (equal (sbw-bootstrap-test--events) '((:require alpha))))))

;; sbw/bootstrap-require

(ert-deftest sbw/bootstrap-require-given-packages-then-requires-each-in-order ()
  (sbw-bootstrap-test--with-fixture nil
    (sbw/bootstrap-require '(beta alpha))
    (should (equal (sbw-bootstrap-test--events) '((:require beta) (:require alpha))))))

;; sbw/bootstrap-packages

(ert-deftest sbw/bootstrap-packages-given-ordinary-packages-then-installs-all-before-configuring-any ()
  (sbw-bootstrap-test--with-fixture '(alpha)
    (sbw/bootstrap-packages (list (sbw-bootstrap-test--package 'alpha)
                                  (sbw-bootstrap-test--package 'beta)))
    (should (equal (sbw-bootstrap-test--events)
                   '((:install alpha) (:install beta) (:configure alpha) (:require beta))))))

(ert-deftest sbw/bootstrap-packages-given-cider-with-config-file-then-it-is-installed-and-configured-like-any-other-package ()
  (sbw-bootstrap-test--with-fixture '(cider)
    (sbw/bootstrap-packages (list (sbw-bootstrap-test--package 'alpha)
                                  (sbw-bootstrap-test--package 'cider)
                                  (sbw-bootstrap-test--package 'beta)))
    (should (equal (sbw-bootstrap-test--events)
                   '((:install alpha) (:install cider) (:install beta) (:require alpha) (:configure cider) (:require beta))))))

(ert-deftest sbw/bootstrap-packages-given-cider-without-config-file-then-it-is-installed-then-required-like-any-other-package ()
  (sbw-bootstrap-test--with-fixture nil
    (sbw/bootstrap-packages (list (sbw-bootstrap-test--package 'cider)
                                  (sbw-bootstrap-test--package 'alpha)))
    (should (equal (sbw-bootstrap-test--events)
                   '((:install cider) (:install alpha) (:require cider) (:require alpha))))))

(ert-deftest sbw/bootstrap-packages-given-config-only-package-then-configures-it-without-installing ()
  (sbw-bootstrap-test--with-fixture '(alpha)
    (sbw/bootstrap-packages (list (sbw-bootstrap-test--package 'alpha :action :config-only)))
    (should (equal (sbw-bootstrap-test--events) '((:configure alpha))))))

(ert-deftest sbw/bootstrap-packages-given-packages-then-status-buffer-lists-each-as-done-and-ends-with-a-done-line ()
  (sbw-bootstrap-test--with-fixture nil
    (sbw/bootstrap-packages (list (sbw-bootstrap-test--package 'alpha)
                                  (sbw-bootstrap-test--package 'beta)))
    (let* ( (status (with-current-buffer sbw/bootstrap--buffer-name (buffer-string))) )
      (should (string-match-p "alpha : Done" status))
      (should (string-match-p "beta : Done" status))
      (should (string-suffix-p "\n\nDone!\n" status)))))

(provide 'sbw-bootstrap-test)
