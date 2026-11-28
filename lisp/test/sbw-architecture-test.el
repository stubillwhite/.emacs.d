;; -*- lexical-binding: t; -*-
(require 'sbw-architecture)

;; violations

(defconst sbw-architecture-test--layers '((:low m-low) (:high m-high)))

(ert-deftest sbw/architecture-violations-given-dependencies-only-on-lower-layers-then-none ()
  (should (null (sbw/architecture-violations :layers sbw-architecture-test--layers
                                             :modules '(m-low m-high)
                                             :edges '((m-high . m-low))))))

(ert-deftest sbw/architecture-violations-given-dependency-on-a-higher-layer-then-reported ()
  (should (equal (sbw/architecture-violations :layers sbw-architecture-test--layers
                                              :modules '(m-low m-high)
                                              :edges '((m-low . m-high)))
                 '((:kind :dependency-not-downward :from m-low :to m-high)))))

(ert-deftest sbw/architecture-violations-given-dependency-within-the-same-layer-then-reported ()
  (should (equal (sbw/architecture-violations :layers '((:one a b))
                                              :modules '(a b)
                                              :edges '((a . b)))
                 '((:kind :dependency-not-downward :from a :to b)))))

(ert-deftest sbw/architecture-violations-given-module-depending-on-itself-then-none ()
  (should (null (sbw/architecture-violations :layers '((:one a))
                                             :modules '(a)
                                             :edges '((a . a))))))

(ert-deftest sbw/architecture-violations-given-module-in-no-layer-then-reported-so-new-modules-must-be-placed ()
  (should (equal (sbw/architecture-violations :layers sbw-architecture-test--layers
                                              :modules '(m-low m-high m-new)
                                              :edges nil)
                 '((:kind :unassigned-module :module m-new)))))

(ert-deftest sbw/architecture-violations-given-layer-entry-for-missing-module-then-reported-so-the-map-cannot-rot ()
  (should (equal (sbw/architecture-violations :layers '((:low m-low m-gone) (:high m-high))
                                              :modules '(m-low m-high)
                                              :edges nil)
                 '((:kind :stale-assignment :module m-gone)))))

(ert-deftest sbw/architecture-violations-given-module-in-two-layers-then-reported ()
  (should (equal (sbw/architecture-violations :layers '((:low m-low) (:high m-low m-high))
                                              :modules '(m-low m-high)
                                              :edges nil)
                 '((:kind :duplicate-assignment :module m-low)))))

(ert-deftest sbw/architecture-violations-given-edge-from-unassigned-module-then-only-the-unassigned-module-is-reported ()
  (should (equal (sbw/architecture-violations :layers sbw-architecture-test--layers
                                              :modules '(m-low m-high m-new)
                                              :edges '((m-new . m-high) (m-low . m-new)))
                 '((:kind :unassigned-module :module m-new)))))

;; edges

(defun sbw-architecture-test--edges (&rest forms-by-module)
  (sbw/architecture-edges :forms-by-module forms-by-module))

(ert-deftest sbw/architecture-edges-given-call-to-function-defined-in-another-module-then-edge ()
  (should (equal (sbw-architecture-test--edges
                  (cons 'mod-a '((defun a-fn () (b-fn))))
                  (cons 'mod-b '((defun b-fn () 1))))
                 '((mod-a . mod-b)))))

(ert-deftest sbw/architecture-edges-given-function-passed-by-quote-then-edge ()
  (should (equal (sbw-architecture-test--edges
                  (cons 'mod-a '((defun a-fn () (mapcar #'b-fn nil) (mapcar 'b-fn nil))))
                  (cons 'mod-b '((defun b-fn (x) x))))
                 '((mod-a . mod-b)))))

(ert-deftest sbw/architecture-edges-given-variable-macro-constant-and-alias-then-edges-for-each-kind-of-definition ()
  (should (equal (sbw-architecture-test--edges
                  (cons 'mod-a '((defun a-fn () (list b-var (b-macro) b-const (b-alias)))))
                  (cons 'mod-b '((defvar b-var 1) (defmacro b-macro () 1) (defconst b-const 2) (defalias 'b-alias '1+))))
                 '((mod-a . mod-b)))))

(ert-deftest sbw/architecture-edges-given-require-of-another-module-then-edge-even-without-any-call ()
  (should (equal (sbw-architecture-test--edges
                  (cons 'mod-a '((require 'mod-b)))
                  (cons 'mod-b '((defun b-fn () 1))))
                 '((mod-a . mod-b)))))

(ert-deftest sbw/architecture-edges-given-require-of-a-library-that-is-not-a-module-then-no-edge ()
  (should (null (sbw-architecture-test--edges
                 (cons 'mod-a '((require 'dash) (provide 'mod-a)))
                 (cons 'mod-b '((defun b-fn () 1)))))))

(ert-deftest sbw/architecture-edges-given-module-using-its-own-definitions-then-no-edge ()
  (should (null (sbw-architecture-test--edges
                 (cons 'mod-a '((defun a-fn () (a-other)) (defun a-other () 1)))))))

(ert-deftest sbw/architecture-edges-given-variable-only-declared-not-defined-then-no-edge-to-the-declaring-module ()
  (should (null (sbw-architecture-test--edges
                 (cons 'mod-a '((defun a-fn () org-thing)))
                 (cons 'mod-b '((defvar org-thing)))))))

(ert-deftest sbw/architecture-edges-given-symbol-defined-in-two-modules-then-edge-to-each ()
  (should (equal (sbw-architecture-test--edges
                  (cons 'mod-a '((defun a-fn () (shared-fn))))
                  (cons 'mod-b '((defun shared-fn () 1)))
                  (cons 'mod-c '((defun shared-fn () 2))))
                 '((mod-a . mod-b) (mod-a . mod-c)))))

(ert-deftest sbw/architecture-edges-given-several-uses-of-the-same-module-then-one-edge ()
  (should (equal (sbw-architecture-test--edges
                  (cons 'mod-a '((defun a-fn () (b-fn) (b-fn) (b-other))))
                  (cons 'mod-b '((defun b-fn () 1) (defun b-other () 2))))
                 '((mod-a . mod-b)))))

;; the repository itself

(ert-deftest sbw/architecture-check-given-this-repository-then-every-module-is-placed-in-a-layer-and-depends-only-downwards ()
  (should (equal (sbw/architecture-check) nil)))

(provide 'sbw-architecture-test)
