;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'sbw-org-review)

(let* ( (start     (days-to-time 0))
        (end       (days-to-time 7))
        (test-file (lambda (x) (format "%s/test/org-review-test/%s" sbw/lisp-path x)))
        (config    (sbw/org-review-config nil nil start end nil))
        (file-text (lambda (x) (f-read-text (funcall test-file x)))) )

  (ert-deftest sbw/org-review-completed-tasks-generate-report-then-expected-report ()
    "sbw/org-review-completed-tasks-generate-report then expected report"
    (let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "completed-tasks-report-input.org")))
            (expected  (funcall file-text "completed-tasks-report-expected.txt"))
            (actual    (sbw/org-review-completed-tasks-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-project-status-generate-report-then-expected-report ()
    :expected-result :failed
    "sbw/org-review-project-status-generate-report then expected report"
    (let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "project-status-report-input.org")))
            (expected  (funcall file-text "project-status-report-expected.txt"))
            (actual    (sbw/org-review-project-status-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-clocked-time-generate-report-then-expected-report ()
    "sbw/org-review-clocked-time-generate-report then expected report"
    (let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "clocked-time-report-input.org")))
            (expected  (funcall file-text "clocked-time-report-expected.txt"))
            (actual    (sbw/org-review-clocked-time-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-new-clocked-time-generate-report-then-expected-report ()
    "sbw/org-review-new-clocked-time-generate-report then expected report"
    (let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "new-clocked-time-report-input.org")))
            (expected  (funcall file-text "new-clocked-time-report-expected.txt"))
            (actual    (sbw/org-review-new-clocked-time-generate-report config summaries)) )
      (should (string= actual expected))))

  (ert-deftest sbw/org-review-tagged-tasks-generate-report-then-expected-report ()
    "sbw/org-review-tagged-tasks-generate-report then only completed tasks with the tag, including archived tags"
    (let* ( (config    (sbw/org-review-config nil nil (date-to-time "2025-09-24 00:00") (date-to-time "2025-09-25 00:00") nil))
            (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "tagged-task-report-input.org")))
            (expected  (funcall file-text "tagged-task-report-expected.txt"))
            (actual    (sbw/org-review-tagged-tasks-generate-report config summaries "selectedTag")) )
      (should (string= actual expected))))
  )

(defun sbw/test-new-report ()
  (let* ( (start     (days-to-time 0))
          (end       (days-to-time 7))
          (test-file (lambda (x) (format "%s/test/org-review-test/%s" sbw/lisp-path x)))
          (config    (sbw/org-review-config nil nil start end nil))
          (file-text (lambda (x) (f-read-text (funcall test-file x)))) )
    (let* ( (summaries (sbw/org-utils-heading-summaries-for-file (funcall test-file "new-clocked-time-report-input.org")))
            (expected  (funcall file-text "new-clocked-time-report-expected.txt"))
            (actual    (sbw/org-review-new-clocked-time-generate-report config summaries)) )
      
      actual
      )))

;; (sbw/test-new-report)

;; completed-in-period?

(defun sbw/org-review-test--period-config ()
  (sbw/org-review-config nil nil (days-to-time 10) (days-to-time 20) nil))

(defun sbw/org-review-test--task (closed state)
  (sbw/ht-create :closed closed :state state))

(ert-deftest sbw/org-review-completed-in-period-given-done-or-cancelled-task-closed-inside-period-then-true ()
  (let* ( (config (sbw/org-review-test--period-config)) )
    (should (sbw/org-review-completed-tasks--completed-in-period? config (sbw/org-review-test--task (days-to-time 15) "DONE")))
    (should (sbw/org-review-completed-tasks--completed-in-period? config (sbw/org-review-test--task (days-to-time 15) "CANCELLED")))))

(ert-deftest sbw/org-review-completed-in-period-given-unfinished-state-then-false-even-if-closed-inside-period ()
  (should-not (sbw/org-review-completed-tasks--completed-in-period?
               (sbw/org-review-test--period-config)
               (sbw/org-review-test--task (days-to-time 15) "TODO"))))

(ert-deftest sbw/org-review-completed-in-period-given-no-closed-time-then-false ()
  (should-not (sbw/org-review-completed-tasks--completed-in-period?
               (sbw/org-review-test--period-config)
               (sbw/org-review-test--task nil "DONE"))))

(ert-deftest sbw/org-review-completed-in-period-given-closed-outside-period-then-false ()
  (let* ( (config (sbw/org-review-test--period-config)) )
    (should-not (sbw/org-review-completed-tasks--completed-in-period? config (sbw/org-review-test--task (days-to-time 5) "DONE")))
    (should-not (sbw/org-review-completed-tasks--completed-in-period? config (sbw/org-review-test--task (days-to-time 25) "DONE")))))

(ert-deftest sbw/org-review-completed-in-period-given-closed-exactly-on-a-boundary-then-false-so-adjacent-periods-never-double-count ()
  (let* ( (config (sbw/org-review-test--period-config)) )
    (should-not (sbw/org-review-completed-tasks--completed-in-period? config (sbw/org-review-test--task (days-to-time 10) "DONE")))
    (should-not (sbw/org-review-completed-tasks--completed-in-period? config (sbw/org-review-test--task (days-to-time 20) "DONE")))))

;; has-tag?

(ert-deftest sbw/org-review-has-tag-given-tag-in-live-tags-then-true ()
  (should (sbw/org-review-tagged-tasks--has-tag? "x" (sbw/ht-create :tags (list "a" "x") :archived-tags nil))))

(ert-deftest sbw/org-review-has-tag-given-tag-only-in-archived-tags-then-true ()
  (should (sbw/org-review-tagged-tasks--has-tag? "x" (sbw/ht-create :tags nil :archived-tags (list "x")))))

(ert-deftest sbw/org-review-has-tag-given-tag-in-neither-then-false ()
  (should-not (sbw/org-review-tagged-tasks--has-tag? "x" (sbw/ht-create :tags (list "a") :archived-tags (list "b")))))

;; clocked-time intersect? and intersection

(defun sbw/org-review-test--days (&rest ds)
  (-map #'days-to-time ds))

(ert-deftest sbw/org-review-clocked-time-intersect-given-overlapping-ranges-then-true-in-either-order ()
  (should (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 0 10 5 15)))
  (should (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 5 15 0 10))))

(ert-deftest sbw/org-review-clocked-time-intersect-given-one-range-inside-the-other-then-true ()
  (should (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 0 10 2 3)))
  (should (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 2 3 0 10))))

(ert-deftest sbw/org-review-clocked-time-intersect-given-ranges-touching-at-a-point-then-true ()
  (should (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 0 5 5 10))))

(ert-deftest sbw/org-review-clocked-time-intersect-given-disjoint-ranges-then-false ()
  (should-not (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 0 4 5 10)))
  (should-not (apply #'sbw/org-review-clocked-time--intersect? (sbw/org-review-test--days 5 10 0 4))))

(ert-deftest sbw/org-review-clocked-time-intersection-given-overlap-then-length-of-overlap-in-seconds ()
  (should (= (* 5 86400) (time-to-seconds (apply #'sbw/org-review-clocked-time--intersection (sbw/org-review-test--days 0 10 5 15)))))
  (should (= (* 1 86400) (time-to-seconds (apply #'sbw/org-review-clocked-time--intersection (sbw/org-review-test--days 0 10 2 3))))))

(ert-deftest sbw/org-review-clocked-time-intersection-given-touching-or-disjoint-ranges-then-zero ()
  (should (= 0 (time-to-seconds (apply #'sbw/org-review-clocked-time--intersection (sbw/org-review-test--days 0 5 5 10)))))
  (should (= 0 (time-to-seconds (apply #'sbw/org-review-clocked-time--intersection (sbw/org-review-test--days 0 4 5 10))))))

;; format-elapsed-time

(ert-deftest sbw/org-review-format-elapsed-time-given-duration-then-zero-padded-hours-and-minutes ()
  (should (equal (sbw/org-review-clocked-time--format-elapsed-time (seconds-to-time 0)) "00:00"))
  (should (equal (sbw/org-review-clocked-time--format-elapsed-time (seconds-to-time (* 90 60))) "01:30"))
  (should (equal (sbw/org-review-clocked-time--format-elapsed-time (seconds-to-time (* 5 60))) "00:05")))

(ert-deftest sbw/org-review-format-elapsed-time-given-more-than-a-day-then-hours-keep-counting ()
  (should (equal (sbw/org-review-clocked-time--format-elapsed-time (seconds-to-time (* 25 3600))) "25:00")))

(ert-deftest sbw/org-review-format-elapsed-time-given-seconds-then-rounds-to-nearest-minute ()
  (should (equal (sbw/org-review-clocked-time--format-elapsed-time (seconds-to-time 29)) "00:00"))
  (should (equal (sbw/org-review-clocked-time--format-elapsed-time (seconds-to-time 31)) "00:01")))

;; next-sprint-end-date

(defun sbw/org-review-test--next-sprint-end-in-days (days-from-base)
  (let* ( (sbw/org-review-sprint-end-date (days-to-time 100))
          (sbw/org-review-sprint-duration-in-days 14)
          (result (sbw/org-review--next-sprint-end-date (days-to-time (+ 100 days-from-base)))) )
    (and result (/ (time-to-seconds result) 86400))))

(ert-deftest sbw/org-review-next-sprint-end-date-given-time-on-or-before-a-sprint-end-then-that-sprint-end ()
  (should (= 100 (sbw/org-review-test--next-sprint-end-in-days -3)))
  (should (= 100 (sbw/org-review-test--next-sprint-end-in-days 0)))
  (should (= 114 (sbw/org-review-test--next-sprint-end-in-days 10))))

(ert-deftest sbw/org-review-next-sprint-end-date-given-time-one-day-after-a-sprint-end-then-still-that-sprint ()
  (should (= 100 (sbw/org-review-test--next-sprint-end-in-days 1))))

(ert-deftest sbw/org-review-next-sprint-end-date-given-time-more-than-a-day-after-a-sprint-end-then-next-sprint ()
  (should (= 114 (sbw/org-review-test--next-sprint-end-in-days 2))))

(ert-deftest sbw/org-review-next-sprint-end-date-given-time-before-the-first-sprint-end-then-the-first-sprint-end ()
  (should (= 100 (sbw/org-review-test--next-sprint-end-in-days -500))))

(ert-deftest sbw/org-review-next-sprint-end-date-given-time-far-in-the-future-then-keeps-counting-sprints-without-limit ()
  (should (= 366 (sbw/org-review-test--next-sprint-end-in-days 258)))
  (should (= 366 (sbw/org-review-test--next-sprint-end-in-days 267)))
  (should (= 380 (sbw/org-review-test--next-sprint-end-in-days 268)))
  (should (= 506 (sbw/org-review-test--next-sprint-end-in-days 400)))
  (should (= 100102 (sbw/org-review-test--next-sprint-end-in-days 100000))))

(ert-deftest sbw/org-review-next-sprint-end-date-with-shipped-config-then-a-sprint-end-covering-the-given-time-for-any-date ()
  (dolist (days (list 19400 20000 25000 40000))
    (let* ( (time   (days-to-time days))
            (result (sbw/org-review--next-sprint-end-date time))
            (end    (/ (time-to-seconds result) 86400))
            (base   (/ (time-to-seconds sbw/org-review-sprint-end-date) 86400)) )
      (should (= 0 (mod (- end base) sbw/org-review-sprint-duration-in-days)))
      (should (>= (+ end 1) days))
      (should (< (+ end 1 (- sbw/org-review-sprint-duration-in-days)) days)))))

(ert-deftest sbw/org-review-config-for-sprint-report-given-time-long-after-the-base-date-then-a-fortnight-ending-on-the-sprint-end ()
  (let* ( (sbw/org-config (sbw/ht-create :all-projects (list "a.org")))
          (time   (days-to-time 25000))
          (config (sbw/org-review-config-for-sprint-report time))
          (start  (sbw/ht-get config :start))
          (end    (sbw/ht-get config :end)) )
    (should end)
    (should (equal end (sbw/org-review--next-sprint-end-date time)))
    (should (= 14 (round (/ (- (time-to-seconds end) (time-to-seconds start)) 86400))))))

;; build-filename and build-title

(ert-deftest sbw/org-review-build-filename-given-prefix-and-dates-then-reports-folder-of-org-directory-with-iso-dates ()
  (let* ( (org-directory "/some/org")
          (start (encode-time 0 0 12 24 9 2025))
          (end   (encode-time 0 0 12 1 10 2025)) )
    (should (equal (sbw/org-review--build-filename "weekly-report" start end)
                   "/some/org/reports/weekly-report-2025-09-24-to-2025-10-01.md"))))

(ert-deftest sbw/org-review-build-filename-given-org-directory-changed-after-loading-then-follows-the-new-directory ()
  (let* ( (start (encode-time 0 0 12 24 9 2025))
          (end   (encode-time 0 0 12 1 10 2025))
          (first-dir  (let* ( (org-directory "/first") ) (sbw/org-review--build-filename "r" start end)))
          (second-dir (let* ( (org-directory "/second") ) (sbw/org-review--build-filename "r" start end))) )
    (should (string-prefix-p "/first/reports/" first-dir))
    (should (string-prefix-p "/second/reports/" second-dir))))

(ert-deftest sbw/org-review-write-tasks-per-file-then-writes-the-report-into-the-reports-folder-of-org-directory ()
  (let* ( (org-directory (make-temp-file "sbw-org-review-test" t)) )
    (unwind-protect
        (cl-letf ( ((symbol-function 'message) #'ignore)
                   ((symbol-function 'find-file) #'ignore) )
          (sbw/org-review--write-tasks-per-file "the report")
          (should (equal (f-read-text (concat org-directory "/reports/tasks-per-file.md")) "the report")))
      (delete-directory org-directory t))))

(ert-deftest sbw/org-review-write-report-given-config-filename-then-writes-the-report-there-and-opens-it ()
  (let* ( (dir (make-temp-file "sbw-org-review-test" t))
          (filename (concat dir "/reports/r.md"))
          (opened nil) )
    (unwind-protect
        (cl-letf ( ((symbol-function 'message) #'ignore)
                   ((symbol-function 'find-file) (lambda (f) (setq opened f))) )
          (should-not (sbw/org-review--write-report (sbw/ht-create :filename filename) "the report"))
          (should (equal (f-read-text filename) "the report"))
          (should (equal opened filename)))
      (delete-directory dir t))))

(defun sbw/org-review-test--summary (filename level)
  (sbw/ht-create :filename filename :level level))

(ert-deftest sbw/org-review-tasks-per-file-report-given-summaries-then-table-with-bar-scaled-to-the-busiest-file ()
  (should (equal (sbw/org-review--tasks-per-file-report
                  (list (sbw/org-review-test--summary "a.org" 2)
                        (sbw/org-review-test--summary "a.org" 2)
                        (sbw/org-review-test--summary "b.org" 2)
                        (sbw/org-review-test--summary "b.org" 2)
                        (sbw/org-review-test--summary "b.org" 2)
                        (sbw/org-review-test--summary "b.org" 2)))
                 (concat "# Tasks per file #\n\n"
                         "| File | Task count | Bar |\n"
                         "|-|-|-|\n"
                         "| a.org | 2 | " (make-string 20 ?█) " |\n"
                         "| b.org | 4 | " (make-string 40 ?█) " |\n"))))

(ert-deftest sbw/org-review-tasks-per-file-report-given-headings-below-level-two-then-they-are-not-counted ()
  (should (equal (sbw/org-review--tasks-per-file-report
                  (list (sbw/org-review-test--summary "a.org" 1)
                        (sbw/org-review-test--summary "a.org" 2)
                        (sbw/org-review-test--summary "a.org" 3)))
                 (concat "# Tasks per file #\n\n"
                         "| File | Task count | Bar |\n"
                         "|-|-|-|\n"
                         "| a.org | 1 | " (make-string 40 ?█) " |\n"))))

(ert-deftest sbw/org-review-tasks-per-file-given-report-written-then-point-at-the-table-and-the-table-aligned ()
  (with-temp-buffer
    (org-mode)
    (cl-letf ( ((symbol-function 'sbw/org-review--get-tasks-per-file) (lambda () "report"))
               ((symbol-function 'sbw/org-review--write-tasks-per-file)
                (lambda (_) (insert "# Title #\n\n| File | Count |\n|-|-|\n| a.org | 10 |\n"))) )
      (sbw/org-review-tasks-per-file)
      (should (equal (line-number-at-pos) 3))
      (should (equal (buffer-substring (point) (point-max))
                     "| File  | Count |\n|-------+-------|\n| a.org |    10 |\n")))))

(ert-deftest sbw/org-review-build-title-given-description-and-dates-then-sentence-with-iso-dates ()
  (let* ( (start (encode-time 0 0 12 24 9 2025))
          (end   (encode-time 0 0 12 1 10 2025)) )
    (should (equal (sbw/org-review--build-title "Weekly report" start end)
                   "Weekly report for 2025-09-24 to 2025-10-01"))))

(provide 'sbw-org-review-test)

