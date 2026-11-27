;; -*- lexical-binding: t; -*-
(require 'sbw-utils)
(require 'sbw-hash-tables)

;; sbw/assq-ensure-is-first

(ert-deftest sbw/assq-ensure-is-first-given-map-then-removes-duplicates-and-ensures-is-first ()
  (let* ( (a-entry (list 'a "a-entry"))
          (b-entry (list 'b "b-entry"))
          (c-entry (list 'c "c-entry")) )
    (should (equal (sbw/assq-ensure-is-first 'a (list a-entry b-entry c-entry)) (list a-entry b-entry c-entry)))
    (should (equal (sbw/assq-ensure-is-first 'b (list a-entry b-entry c-entry)) (list b-entry a-entry c-entry)))
    (should (equal (sbw/assq-ensure-is-first 'c (list a-entry b-entry c-entry)) (list c-entry a-entry b-entry)))
    (should (equal (sbw/assq-ensure-is-first 'a (list a-entry b-entry a-entry)) (list a-entry b-entry)))))

;; sbw/assq-ensure-is-last

(ert-deftest sbw/assq-ensure-is-last-given-map-then-removes-duplicates-and-ensures-is-last ()
  (let* ( (a-entry (list 'a "a-entry"))
          (b-entry (list 'b "b-entry"))
          (c-entry (list 'c "c-entry")) )
    (should (equal (sbw/assq-ensure-is-last 'a (list a-entry b-entry c-entry)) (list b-entry c-entry a-entry)))
    (should (equal (sbw/assq-ensure-is-last 'b (list a-entry b-entry c-entry)) (list a-entry c-entry b-entry)))
    (should (equal (sbw/assq-ensure-is-last 'c (list a-entry b-entry c-entry)) (list a-entry b-entry c-entry)))
    (should (equal (sbw/assq-ensure-is-last 'a (list a-entry b-entry a-entry)) (list b-entry a-entry)))))

(ert-deftest sbw/assq-ensure-is-first-given-absent-key-then-prepends-nil-entry ()
  (let* ( (a-entry (list 'a "a-entry")) )
    (should (equal (sbw/assq-ensure-is-first 'z (list a-entry)) (list nil a-entry)))))

(ert-deftest sbw/assq-ensure-is-last-given-absent-key-then-appends-nil-entry ()
  (let* ( (a-entry (list 'a "a-entry")) )
    (should (equal (sbw/assq-ensure-is-last 'z (list a-entry)) (list a-entry nil)))))

(ert-deftest sbw/assq-ensure-is-first-given-key-not-at-head-then-destroys-it-in-the-original-list ()
  (let* ( (original (list (cons 'a 1) (cons 'b 2) (cons 'c 3))) )
    (sbw/assq-ensure-is-first 'b original)
    (should (equal original (list (cons 'a 1) (cons 'c 3))))))

(ert-deftest sbw/assq-ensure-is-first-given-key-at-head-then-leaves-original-list-intact ()
  (let* ( (original (list (cons 'a 1) (cons 'b 2) (cons 'c 3))) )
    (sbw/assq-ensure-is-first 'a original)
    (should (equal original (list (cons 'a 1) (cons 'b 2) (cons 'c 3))))))

;; sbw/ensure-mode-has-precedence

(defun sbw/utils-test--map-alist ()
  (list (cons 'a "a-map") (cons 'b "b-map") (cons 'c "c-map")))

(ert-deftest sbw/ensure-mode-has-precedence-given-mode-already-first-then-minor-mode-map-alist-is-unchanged ()
  (let* ( (minor-mode-map-alist (sbw/utils-test--map-alist)) )
    (sbw/ensure-mode-has-precedence 'a)
    (should (equal minor-mode-map-alist (sbw/utils-test--map-alist)))))

(ert-deftest sbw/ensure-mode-has-precedence-given-mode-not-first-then-returns-the-reordered-list-but-never-installs-it ()
  (let* ( (minor-mode-map-alist (sbw/utils-test--map-alist)) )
    (should (equal (sbw/ensure-mode-has-precedence 'c)
                   (list (cons 'c "c-map") (cons 'a "a-map") (cons 'b "b-map"))))
    (should-not (eq 'c (car (car minor-mode-map-alist))))))

(ert-deftest sbw/ensure-mode-has-precedence-given-mode-in-the-middle-then-removes-its-keymap-from-minor-mode-map-alist ()
  (let* ( (minor-mode-map-alist (sbw/utils-test--map-alist)) )
    (sbw/ensure-mode-has-precedence 'b)
    (should (equal minor-mode-map-alist (list (cons 'a "a-map") (cons 'c "c-map"))))))

(ert-deftest sbw/ensure-mode-has-precedence-given-mode-last-then-removes-its-keymap-from-minor-mode-map-alist ()
  (let* ( (minor-mode-map-alist (sbw/utils-test--map-alist)) )
    (sbw/ensure-mode-has-precedence 'c)
    (should (equal minor-mode-map-alist (list (cons 'a "a-map") (cons 'b "b-map"))))))

(ert-deftest sbw/ensure-mode-has-precedence-given-symbol-that-is-not-a-mode-then-minor-mode-map-alist-is-unchanged ()
  (let* ( (minor-mode-map-alist (sbw/utils-test--map-alist)) )
    (sbw/ensure-mode-has-precedence 'sbw/cider-minor-mode-keymap)
    (should (equal minor-mode-map-alist (sbw/utils-test--map-alist)))))

;; sbw/truncate-string

(ert-deftest sbw/truncate-string-given-zero-width-then-drops-only-last-char-and-adds-ellipsis ()
  (should (equal (sbw/truncate-string "abc" 0) (concat "ab" "…"))))

(ert-deftest sbw/truncate-string-given-empty-string-then-returns-empty-string ()
  (should (equal (sbw/truncate-string "" 0) "")))

(ert-deftest sbw/truncate-string-given-string-shorter-then-returns-string-unchanged ()
  (let* ( (s "This is a test") )
    (should (equal (sbw/truncate-string s 14) "This is a test"))))

(ert-deftest sbw/truncate-string-given-string-longer-then-returns-string-truncated ()
  (let* ( (s "This is a test") )
    (should (equal (sbw/truncate-string s 13) (concat "This is a te" "\u2026")))))

;; sbw/collect-by

(ert-deftest sbw/collect-by-given-items-then-groups-them-by-key-function-newest-first ()
  (let* ( (groups (sbw/collect-by (lambda (n) (if (cl-evenp n) 'even 'odd)) (list 1 2 3 4 5))) )
    (should (equal (sbw/ht-get groups 'odd) (list 5 3 1)))
    (should (equal (sbw/ht-get groups 'even) (list 4 2)))))

(ert-deftest sbw/collect-by-given-no-items-then-returns-empty-table ()
  (should (equal (sbw/ht-keys (sbw/collect-by #'identity nil)) nil)))

(ert-deftest sbw/collect-by-given-structurally-equal-keys-then-groups-them-together ()
  (let* ( (groups (sbw/collect-by #'car (list (list (list 1 2) "x") (list (list 1 2) "y")))) )
    (should (= 1 (length (sbw/ht-keys groups))))))

;; sbw/inc, sbw/dec

(ert-deftest sbw/inc-and-dec-given-number-then-add-and-subtract-one ()
  (should (= (sbw/inc 1) 2))
  (should (= (sbw/dec 1) 0)))

;; sbw/current-script-dir

(ert-deftest sbw/current-script-dir-given-no-file-being-loaded-then-returns-default-directory ()
  (let* ( (load-file-name nil)
          (default-directory "/some/dir/") )
    (should (equal (sbw/current-script-dir) "/some/dir/"))))

(ert-deftest sbw/current-script-dir-given-file-being-loaded-then-returns-its-directory ()
  (let* ( (load-file-name "/path/to/script.el") )
    (should (equal (sbw/current-script-dir) "/path/to/"))))

;; sbw/unfill-paragraph, sbw/unfill-region

(ert-deftest sbw/unfill-paragraph-joins-wrapped-lines-so-prose-can-be-pasted-elsewhere ()
  (with-temp-buffer
    (insert "one two\nthree four\n")
    (goto-char (point-min))
    (sbw/unfill-paragraph)
    (should (equal (buffer-string) "one two three four\n"))))

(ert-deftest sbw/unfill-region-joins-wrapped-lines-only-within-region ()
  (with-temp-buffer
    (insert "one two\nthree four\n\nfive\nsix\n")
    (sbw/unfill-region (point-min) (+ (point-min) (length "one two\nthree four\n")))
    (should (equal (buffer-string) "one two three four\n\nfive\nsix\n"))))

(provide 'sbw-utils-test)
