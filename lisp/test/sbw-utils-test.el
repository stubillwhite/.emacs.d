;; -*- lexical-binding: t; -*-
(require 'sbw-utils)
(require 'sbw-hash-tables)

;; sbw/truncate-string

(ert-deftest sbw/truncate-string-given-zero-width-then-returns-empty-string-so-result-never-exceeds-width ()
  (should (equal (sbw/truncate-string "abc" 0) "")))

(ert-deftest sbw/truncate-string-given-negative-width-then-returns-empty-string ()
  (should (equal (sbw/truncate-string "abc" -3) "")))

(ert-deftest sbw/truncate-string-given-width-one-then-returns-just-the-ellipsis ()
  (should (equal (sbw/truncate-string "abc" 1) "\u2026")))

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
