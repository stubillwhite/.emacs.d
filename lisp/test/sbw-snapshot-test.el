(require 'sbw-snapshot)

;; sbw/snapshot-render-binding

(ert-deftest sbw/snapshot-render-binding-given-named-command-then-renders-its-name ()
  (should (equal (sbw/snapshot-render-binding 'forward-char) "forward-char")))

(ert-deftest sbw/snapshot-render-binding-given-anonymous-function-then-masks-it-because-printed-form-is-unstable ()
  (should (equal (sbw/snapshot-render-binding (lambda () (interactive) 1)) "<anonymous>")))

(ert-deftest sbw/snapshot-render-binding-given-keyboard-macro-then-renders-macro-contents ()
  (should (equal (sbw/snapshot-render-binding "abc") "<macro \"abc\">")))

(ert-deftest sbw/snapshot-render-binding-given-nil-then-renders-nil-so-unbinding-is-detected ()
  (should (equal (sbw/snapshot-render-binding nil) "nil")))

;; sbw/snapshot-render-keymap

(ert-deftest sbw/snapshot-render-keymap-given-flat-map-then-lists-sorted-key-to-command-lines ()
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "b") 'beta)
    (define-key map (kbd "a") 'alpha)
    (should (equal (sbw/snapshot-render-keymap map)
                   '("a -> alpha" "b -> beta")))))

(ert-deftest sbw/snapshot-render-keymap-given-prefix-map-then-renders-full-key-sequences ()
  (let ((map (make-sparse-keymap))
        (prefix (make-sparse-keymap)))
    (define-key prefix (kbd "x") 'inner)
    (define-key map (kbd "C-c") prefix)
    (should (equal (sbw/snapshot-render-keymap map) '("C-c x -> inner")))))

(ert-deftest sbw/snapshot-render-keymap-given-self-referencing-map-then-terminates-and-marks-the-cycle-so-it-stays-visible ()
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") 'alpha)
    (define-key map (kbd "C-c") map)
    (should (equal (sbw/snapshot-render-keymap map) '("C-c -> <cycle>" "a -> alpha")))))

(ert-deftest sbw/snapshot-render-keymap-given-same-bindings-in-different-order-then-output-is-identical ()
  (let ((one (make-sparse-keymap))
        (two (make-sparse-keymap)))
    (define-key one (kbd "a") 'alpha)
    (define-key one (kbd "b") 'beta)
    (define-key two (kbd "b") 'beta)
    (define-key two (kbd "a") 'alpha)
    (should (equal (sbw/snapshot-render-keymap one) (sbw/snapshot-render-keymap two)))))

;; sbw/snapshot-render-hook

(ert-deftest sbw/snapshot-render-hook-given-functions-then-lists-them-in-run-order ()
  (should (equal (sbw/snapshot-render-hook 'sample-hook '(first second))
                 "sample-hook: first second")))

(ert-deftest sbw/snapshot-render-hook-given-anonymous-function-then-masks-it ()
  (should (equal (sbw/snapshot-render-hook 'sample-hook (list 'first (lambda () 1)))
                 "sample-hook: first <anonymous>")))

(ert-deftest sbw/snapshot-render-hook-given-single-function-value-then-treats-it-as-one-entry ()
  (should (equal (sbw/snapshot-render-hook 'sample-hook 'only)
                 "sample-hook: only")))

;; sbw/snapshot-render-section

(ert-deftest sbw/snapshot-render-section-given-title-and-lines-then-delimits-them-so-diffs-localise-to-a-section ()
  (should (equal (sbw/snapshot-render-section "keys" '("a" "b"))
                 "== keys ==\na\nb\n")))

(provide 'sbw-snapshot-test)
