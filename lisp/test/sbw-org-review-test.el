;; -*- lexical-binding: t; -*-
(require 'sbw-org-review)

(lexical-let* ( (start     (days-to-time 0))
                (end       (days-to-time 7))
                (test-file (lambda (x) (format "%s/test/org-review-test/%s" sbw/lisp-path x)))
                (config    (sbw/org-review-config nil nil start end nil))
                (file-text (lambda (x) (f-read-text (funcall test-file x)))) )

  (ert-deftest sbw/org-review-completed-tasks-generate-report-then-expected-report ()
    "sbw/org-review-completed-tasks-generate-report then expected report"
    (lexical-let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "completed-tasks-report-input.org")))
                    (expected  (funcall file-text "completed-tasks-report-expected.txt"))
                    (actual    (sbw/org-review-completed-tasks-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-project-status-generate-report-then-expected-report ()
    :expected-result :failed
    "sbw/org-review-project-status-generate-report then expected report"
    (lexical-let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "project-status-report-input.org")))
                    (expected  (funcall file-text "project-status-report-expected.txt"))
                    (actual    (sbw/org-review-project-status-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-clocked-time-generate-report-then-expected-report ()
    "sbw/org-review-clocked-time-generate-report then expected report"
    (lexical-let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "clocked-time-report-input.org")))
                    (expected  (funcall file-text "clocked-time-report-expected.txt"))
                    (actual    (sbw/org-review-clocked-time-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-new-clocked-time-generate-report-then-expected-report ()
    "sbw/org-review-new-clocked-time-generate-report then expected report"
    (lexical-let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "new-clocked-time-report-input.org")))
                    (expected  (funcall file-text "new-clocked-time-report-expected.txt"))
                    (actual    (sbw/org-review-new-clocked-time-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-tagged-tasks-generate-report-then-expected-report ()
    "sbw/org-review-tagged-tasks-generate-report then only completed tasks with the tag, including archived tags"
    (lexical-let* ( (config    (sbw/org-review-config nil nil (date-to-time "2025-09-24 00:00") (date-to-time "2025-09-25 00:00") nil))
                    (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "tagged-task-report-input.org")))
                    (expected  (funcall file-text "tagged-task-report-expected.txt"))
                    (actual    (sbw/org-review-tagged-tasks-generate-report config summaries "selectedTag")) )
      (should (string= actual expected))))
  )

(defun sbw/test-new-report ()
  (lexical-let* ( (start     (days-to-time 0))
                  (end       (days-to-time 7))
                  (test-file (lambda (x) (format "%s/test/org-review-test/%s" sbw/lisp-path x)))
                  (config    (sbw/org-review-config nil nil start end nil))
                  (file-text (lambda (x) (f-read-text (funcall test-file x)))) )
    (lexical-let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "new-clocked-time-report-input.org")))
                    (expected  (funcall file-text "new-clocked-time-report-expected.txt"))
                    (actual    (sbw/org-review-new-clocked-time-generate-report config summaries)) )
      
      actual
      )))

;; (sbw/test-new-report)

(provide 'sbw-org-review-test)

