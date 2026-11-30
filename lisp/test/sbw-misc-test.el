;; -*- lexical-binding: t; -*-
(require 'sbw-misc)

;; should-be-read-only-p

(ert-deftest should-be-read-only-p-given-log-file-then-true ()
  (should (should-be-read-only-p "/var/app/server.log")))

(ert-deftest should-be-read-only-p-given-path-ending-in-log-without-dot-then-false ()
  (should-not (should-be-read-only-p "/usr/share/catalog")))

(ert-deftest should-be-read-only-p-given-dot-log-in-the-middle-of-the-name-then-false ()
  (should-not (should-be-read-only-p "/var/app/server.log.txt")))

(ert-deftest should-be-read-only-p-given-file-in-downloads-then-true ()
  (should (should-be-read-only-p (concat (getenv "HOME") "/Downloads/report.txt"))))

(ert-deftest should-be-read-only-p-given-ordinary-file-then-false ()
  (should-not (should-be-read-only-p "/home/me/project/notes.org")))

(ert-deftest should-be-read-only-p-given-custom-patterns-then-uses-them ()
  (let* ( (auto-read-only-patterns (list "\\.lock\\'")) )
    (should (should-be-read-only-p "/tmp/a.lock"))
    (should-not (should-be-read-only-p "/tmp/a.log"))))

;; sbw/fix-smart-punctuation

(defun sbw-misc-test--fixed (text)
  (with-temp-buffer
    (insert text)
    (sbw/fix-smart-punctuation)
    (buffer-string)))

(ert-deftest sbw/fix-smart-punctuation-given-curly-quotes-then-straight-quotes ()
  (should (equal (sbw-misc-test--fixed "‘a’ “b”") "'a' \"b\"")))

(ert-deftest sbw/fix-smart-punctuation-given-dashes-then-hyphens ()
  (should (equal (sbw-misc-test--fixed "a–b—c") "a-b-c")))

(ert-deftest sbw/fix-smart-punctuation-given-windows-1252-quote-codepoints-then-straight-quotes ()
  (should (equal (sbw-misc-test--fixed "\u0091a\u0092 \u0093b\u0094 ´c") "'a' \"b\" 'c")))

(ert-deftest sbw/fix-smart-punctuation-given-invisible-or-non-breaking-space-then-removed-or-plain-space ()
  (should (equal (sbw-misc-test--fixed "a​b c") "ab c")))

(ert-deftest sbw/fix-smart-punctuation-given-arrow-and-ellipsis-then-ascii-spellings ()
  (should (equal (sbw-misc-test--fixed "a → b…") "a => b...")))

(ert-deftest sbw/fix-smart-punctuation-given-plain-text-then-unchanged ()
  (should (equal (sbw-misc-test--fixed "plain 'text' - here") "plain 'text' - here")))

(ert-deftest sbw/fix-smart-punctuation-given-repeated-characters-then-replaces-all ()
  (should (equal (sbw-misc-test--fixed "’’ x ’") "'' x '")))

(ert-deftest sbw/fix-smart-punctuation-leaves-point-where-it-was ()
  (with-temp-buffer
    (insert "a’b c")
    (goto-char 3)
    (sbw/fix-smart-punctuation)
    (should (= (point) 3))))

;; sbw/clean-up-text

(ert-deftest sbw/clean-up-text-given-messy-text-then-removes-tabs-fancy-punctuation-and-trailing-whitespace ()
  (with-temp-buffer
    (insert "\tit’s  \nnext ")
    (sbw/clean-up-text)
    (should (equal (buffer-string) "        it's\nnext"))))

(provide 'sbw-misc-test)
