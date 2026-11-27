;; -*- lexical-binding: t; -*-
(require 'sbw-lint)

(ert-deftest sbw/lint-parse-bytecomp-log-given-warning-lines-then-findings-without-positions ()
  "Positions shift whenever code above them changes, so findings must not include them or the baseline would churn"
  (let* ((log (concat "In toplevel form:\n"
                      "/path/to/lisp/sbw-time.el:12:3: Warning: the function ‘compose’ is not known to be defined.\n"
                      "/path/to/lisp/sbw-time.el:99:1: Warning: reference to free variable ‘x’\n")))
    (should (equal (sbw/lint-parse-bytecomp-log log)
                   '("sbw-time.el: the function ‘compose’ is not known to be defined."
                     "sbw-time.el: reference to free variable ‘x’")))))

(ert-deftest sbw/lint-parse-bytecomp-log-given-no-warnings-then-no-findings ()
  "A clean compile must produce an empty list so a clean file needs no baseline entries"
  (should (null (sbw/lint-parse-bytecomp-log "Compiling file /path/sbw-time.el at Fri\n"))))

(ert-deftest sbw/lint-parse-checkdoc-log-given-diagnostics-then-findings-without-positions ()
  "Checkdoc output must be reduced to the same file-and-message shape as byte-compile findings"
  (let* ((log (concat "Buffer sbw-time.el\n"
                      "/path/to/lisp/sbw-time.el:7: First sentence should end with punctuation\n")))
    (should (equal (sbw/lint-parse-checkdoc-log log)
                   '("sbw-time.el: First sentence should end with punctuation")))))

(ert-deftest sbw/lint-ratchet-given-finding-not-in-baseline-then-reported-as-new ()
  "The point of the ratchet is that new warnings fail the build"
  (let* ((result (sbw/lint-ratchet :findings '("a.el: old" "a.el: fresh")
                                   :baseline '("a.el: old"))))
    (should (equal (sbw/ht-get result :new) '("a.el: fresh")))
    (should (null (sbw/ht-get result :stale)))))

(ert-deftest sbw/lint-ratchet-given-baseline-entry-no-longer-found-then-reported-as-stale ()
  "Fixed warnings must be removed from the baseline so the allowance can only shrink"
  (let* ((result (sbw/lint-ratchet :findings '("a.el: old")
                                   :baseline '("a.el: old" "b.el: fixed"))))
    (should (null (sbw/ht-get result :new)))
    (should (equal (sbw/ht-get result :stale) '("b.el: fixed")))))

(ert-deftest sbw/lint-ratchet-given-duplicate-finding-beyond-baseline-count-then-extra-is-new ()
  "A second identical warning in the same file is a regression even though the message is already baselined"
  (let* ((result (sbw/lint-ratchet :findings '("a.el: dup" "a.el: dup")
                                   :baseline '("a.el: dup"))))
    (should (equal (sbw/ht-get result :new) '("a.el: dup")))))

(ert-deftest sbw/lint-ratchet-given-findings-equal-baseline-then-passed ()
  "Existing debt alone must not fail the build"
  (let* ((result (sbw/lint-ratchet :findings '("a.el: x" "b.el: y")
                                   :baseline '("b.el: y" "a.el: x"))))
    (should (sbw/lint-ratchet-passed? result))))

(ert-deftest sbw/lint-ratchet-given-new-or-stale-then-not-passed ()
  "Both regressions and unreduced baselines must fail"
  (should-not (sbw/lint-ratchet-passed? (sbw/lint-ratchet :findings '("a.el: x") :baseline nil)))
  (should-not (sbw/lint-ratchet-passed? (sbw/lint-ratchet :findings nil :baseline '("a.el: x")))))

(provide 'sbw-lint-test)
