;;; sbw-org-review.el --- Org review reports  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'sbw-org-utils)
(require 'sbw-org-config)
(require 'sbw-time)
(require 'org)
(require 's)
(require 'ht)

(defun sbw/org-review--report-dir ()
  (concat org-directory "/reports"))

;; General reporting utilities

(defun sbw/org-review-utils--concat-summaries (summary-map f-fmt &optional f-sort)
  (-let* ( (default-sort (lambda (a b) (string< (sbw/ht-get a :heading) (sbw/ht-get b :heading))))
           (f-sort       (or f-sort default-sort)) )
    (sbw/ht-map-vals
     (lambda (summaries)
       (-reduce-from
        (lambda (acc s)
          (concat acc (funcall f-fmt s)))
        ""
        (-sort f-sort summaries)))
     summary-map)))

(defun sbw/org-review-utils--concat-categories (summary-map f-fmt &optional f-sort)
  (-let* ( (default-sort 'string<)
           (f-sort       (or f-sort default-sort)) )
    (-reduce-from
     (lambda (acc c)
       (concat acc (funcall f-fmt c) (sbw/ht-get summary-map c) "\n"))
     ""
     (-sort f-sort (sbw/ht-keys summary-map)))))

;;
;; Report: Completed tasks
;;

(defun sbw/org-review-completed-tasks--completed-in-period? (config x)
  (let* ( (start  (sbw/ht-get config :start))
          (end    (sbw/ht-get config :end))
          (closed (sbw/ht-get x :closed)) )
    (and
     closed
     (time-less-p start closed)
     (time-less-p closed end)
     (or (equal (sbw/ht-get x :state) "DONE")
         (equal (sbw/ht-get x :state) "CANCELLED")))))

(defun sbw/org-review-completed-tasks--collect-by-category (summaries)
  (sbw/collect-by (lambda (y) (sbw/ht-get y :category)) summaries))

(defun sbw/org-review-completed-tasks--construct-report (summary-map)
  (concat
   (sbw/org-review-utils--concat-categories
    (sbw/org-review-utils--concat-summaries summary-map
                                            (lambda (x) (format "    - %s %s\n" (sbw/ht-get x :state) (sbw/ht-get x :heading))))
    (lambda (x) (format "- %s\n" x)))
   "\n"))

(defun sbw/org-review-completed-tasks-generate-report (config summaries)
  (->> summaries
       (-filter (-partial 'sbw/org-review-completed-tasks--completed-in-period? config))
       (sbw/org-review-completed-tasks--collect-by-category)
       (sbw/org-review-completed-tasks--construct-report)))

;;
;; Report: Tagged tasks
;;

;; TODO - Function naming
(defun sbw/org-review-tagged-tasks--has-tag? (tag x)
  (or
   (-contains? (sbw/ht-get x :tags) tag)
   (-contains? (sbw/ht-get x :archived-tags) tag)
   ))

(defun sbw/org-review-tagged-tasks-generate-report (config summaries tag)
  (->> summaries
       (-filter (-partial 'sbw/org-review-tagged-tasks--has-tag? tag))
       (-filter (-partial 'sbw/org-review-completed-tasks--completed-in-period? config))
       (sbw/org-review-completed-tasks--collect-by-category)
       (sbw/org-review-completed-tasks--construct-report)))

;;
;; Report: Clocked time
;;

(defvar sbw/org-review-clocked-time--time-zero (seconds-to-time 0))

(defun sbw/org-review-clocked-time--sum-times (times)
  (-reduce-from 'time-add sbw/org-review-clocked-time--time-zero times))

(defun sbw/org-review-clocked-time--intersect? (t1-start t1-end t2-start t2-end)
  (-let* ( (lt-eq? (lambda (a b) (or (equal a b) (time-less-p a b)))) )
    (or
     (and (funcall lt-eq? t2-start t1-start) (funcall lt-eq? t1-start t2-end))
     (and (funcall lt-eq? t1-start t2-start) (funcall lt-eq? t2-start t1-end)))))

(defun sbw/org-review-clocked-time--intersection (t1-start t1-end t2-start t2-end)
  (if (sbw/org-review-clocked-time--intersect? t1-start t1-end t2-start t2-end)
      (-let* ( (start (sbw/time-max t1-start t2-start))
               (end   (sbw/time-min t1-end   t2-end)) )
        (time-subtract end start))
    sbw/org-review-clocked-time--time-zero))

(defun sbw/org-review-clocked-time--time-clocked-in-period (config clock-line)
  (-let* ( ((&hash :start start :end end) config)
           (re     "\\(?:\\(\\[.*?\\]\\)-+\\(\\[.*?\\]\\)\\)")
           (match  (s-match re clock-line)) )
    (if match
        (-let* ( (tstart (org-time-string-to-time (nth 1 match)))
                 (tend   (org-time-string-to-time (nth 2 match))) )
          (sbw/org-review-clocked-time--intersection start end tstart tend))
      sbw/org-review-clocked-time--time-zero)))

(defun sbw/org-review-clocked-time--total-time-clocked-in-period (config summary)
  (sbw/org-review-clocked-time--sum-times
   (-map
    (lambda (x) (sbw/org-review-clocked-time--time-clocked-in-period config x))
    (sbw/ht-get summary :clock))))

(defun sbw/org-review-clocked-time--add-total-time-clocked-in-period (config summaries)
  (-map
   (lambda (x) (sbw/ht-assoc x :clocked-in-period (sbw/org-review-clocked-time--total-time-clocked-in-period config x)))
   summaries))

(defun sbw/org-review-clocked-time--some-time-clocked-in-period? (_config summary)
  (time-less-p sbw/org-review-clocked-time--time-zero (sbw/ht-get summary :clocked-in-period)))

(defun sbw/org-review-clocked-time--collect-by (f l)
  (-reduce-from
   (lambda (acc x)
     (let* ( (k (funcall f x))
             (v (sbw/ht-get acc k (list))) )
       (sbw/ht-assoc acc k (cons x v))))
   (sbw/ht-create)
   l))

(defun sbw/org-review-clocked-time--collect-by-category (summaries)
  (sbw/org-review-clocked-time--collect-by
   (lambda (x) (sbw/ht-get x :category))
   summaries))

(defun sbw/org-review-clocked-time--map-over-vals (f summary-map)
  (let* ( (f f) )
    (sbw/ht-map-vals
     (lambda (x) (-map f x))
     summary-map)))

(defun sbw/org-review-clocked-time--add-category-totals (summary-map)
  (-let* ( (get-clocked     (lambda (x) (sbw/ht-get x :clocked-in-period)))
           (sum-category    (lambda (x) (sbw/org-review-clocked-time--sum-times (-map get-clocked x))))
           (category-totals (sbw/ht-map-vals sum-category summary-map))
           (add-total       (lambda (x) (sbw/ht-assoc x :category-total
                                                 (sbw/ht-get category-totals (sbw/ht-get x :category))))) )
    (sbw/ht-map-vals
     (lambda (summaries) (-map add-total summaries))
     summary-map)))

(defun sbw/org-review-clocked-time--format-elapsed-time (time)
  (-let* ( (t-min   (round (/ (time-to-seconds time) 60)))
           (hours   (/ t-min 60))
           (minutes (mod t-min 60)) )
    (format "%02d:%02d" hours minutes)))

(defun sbw/org-review-clocked-time--format-summary (summary)
  (-let* ( (clocked (sbw/ht-get summary :clocked-in-period))
           (total   (sbw/ht-get summary :category-total)) )
    (format "%s *[%.0f%%, %s]*"
            (sbw/ht-get summary :heading)
            (* 100 (/ (time-to-seconds clocked) (time-to-seconds total)))
            (sbw/org-review-clocked-time--format-elapsed-time clocked))))

(defun sbw/org-review-clocked-time--construct-report (summary-map)
  (concat
   (sbw/org-review-utils--concat-categories
    (sbw/org-review-utils--concat-summaries
     summary-map
     (lambda (x)   (format "    - %s\n" (sbw/org-review-clocked-time--format-summary x)))
     (lambda (x y) (not (time-less-p (sbw/ht-get x :clocked-in-period) (sbw/ht-get y :clocked-in-period)))))
    (lambda (x)   (format "- %s\n" x)))
   "\n"))

;; TODO Replace with partial
(defun sbw/org-review-clocked-time-generate-report (config summaries)
  (-let* ( (-add-total-time-clocked-in-period (lambda (x) (sbw/org-review-clocked-time--add-total-time-clocked-in-period config x)))
           (-some-time-clocked-in-period?     (lambda (x) (sbw/org-review-clocked-time--some-time-clocked-in-period? config x))) )
    (->> summaries
         (funcall -add-total-time-clocked-in-period)
         (-filter -some-time-clocked-in-period?)
         (sbw/org-review-clocked-time--collect-by-category)
         (sbw/org-review-clocked-time--add-category-totals)
         (sbw/org-review-clocked-time--construct-report))))


(defun sbw/org-review-new-clocked-time--add-category-totals (summary-map)
  (-let* ( (get-clocked     (lambda (x) (sbw/ht-get x :clocked-in-period)))
           (sum-category    (lambda (x) (sbw/org-review-clocked-time--sum-times (-map get-clocked x))))
           (category-totals (sbw/ht-map-vals sum-category summary-map))
           (add-total       (lambda (x) (sbw/ht-assoc x :category-total
                                                 (sbw/ht-get category-totals (sbw/ht-get x :category))))) )
    (sbw/ht-map-vals
     (lambda (summaries) (-map add-total summaries))
     summary-map)))

(defun sbw/org-review-new-clocked-time--format-category (category category-total grand-total)
  (format "- %s *[%.0f%%, %s]*\n"
          category
          (* 100 (/ (time-to-seconds category-total) (time-to-seconds grand-total)))
          (sbw/org-review-clocked-time--format-elapsed-time category-total)))

(defun sbw/org-review-new-clocked-time--construct-report (summary-map)
  (-let* ( (category-totals (sbw/ht-map-vals (lambda (x) (sbw/ht-get (car x) :category-total)) summary-map))
           (grand-total     (sbw/org-review-clocked-time--sum-times (sbw/ht-vals category-totals)))
           (task-lines      (sbw/org-review-utils--concat-summaries
                             summary-map
                             (lambda (x)   (format "    - %s\n" (sbw/org-review-clocked-time--format-summary x)))
                             (lambda (x y) (not (time-less-p (sbw/ht-get x :clocked-in-period) (sbw/ht-get y :clocked-in-period)))))) )
    (concat
     (->> (sbw/ht-keys summary-map)
          (-sort 'string<)
          (-map (lambda (category)
                  (concat (sbw/org-review-new-clocked-time--format-category category (sbw/ht-get category-totals category) grand-total)
                          (sbw/ht-get task-lines category))))
          (apply 'concat))
     "\n\n")))

(defun sbw/org-review-new-clocked-time-generate-report (config summaries)
  (-let* ( (-add-total-time-clocked-in-period (lambda (x) (sbw/org-review-clocked-time--add-total-time-clocked-in-period config x)))
           (-some-time-clocked-in-period?     (lambda (x) (sbw/org-review-clocked-time--some-time-clocked-in-period? config x))) )
    (->> summaries
         (funcall -add-total-time-clocked-in-period)
         (-filter -some-time-clocked-in-period?)
         (sbw/org-review-clocked-time--collect-by-category)
         (sbw/org-review-new-clocked-time--add-category-totals)
         (sbw/org-review-new-clocked-time--construct-report))))

;;
;; Master report
;;

(defun sbw/org-review--heading-summaries (config)
  (let* ( (org-files (sbw/ht-get config :org-files)) )
    (-mapcat 'sbw/org-utils-heading-summaries-for-file org-files)))

(defun sbw/org-review--write-report (config report)
  (let* ( (filename (sbw/ht-get config :filename))
          (revert-without-query (list filename)) )
    (f-mkdir (f-dirname filename))
    (with-temp-file filename (insert report))
    (message (format "Created '%s'" filename))
    (find-file filename)
    nil))

(defun sbw/org-review--markdown-header (level s)
  (let* ( (marker (s-repeat level "#")) )
    (format "%s %s %s\n\n" marker s marker)))

(defun sbw/org-review--markdown-body (s)
  (format "%s\n\n" s))

(defun sbw/org-review--build-report (config)
  (let* ( (summaries (sbw/org-review--heading-summaries config)) )
    (concat
     (sbw/org-review--markdown-header 1 (sbw/ht-get config :title))
     (sbw/org-review--markdown-header 2 "Completed tasks")
     (sbw/org-review--markdown-body "Tasks moved into a completed or cancelled state.")
     (sbw/org-review-completed-tasks-generate-report config summaries)
     (sbw/org-review--markdown-header 2 "Activity")
     (sbw/org-review--markdown-body "Time spent on both completed and still incomplete tasks.")
     (sbw/org-review-clocked-time-generate-report config summaries))))

(defun sbw/org-review--build-tagged-report (config)
  (let* ( (summaries (sbw/org-review--heading-summaries config)) )
    (concat
     (sbw/org-review--markdown-header 1 (sbw/ht-get config :title))
     (sbw/org-review--markdown-header 2 "Focus tasks")
     (sbw/org-review-tagged-tasks-generate-report config summaries "focus")
     )))

(defun sbw/org-review-generate (config)
  "Generate the report described by CONFIG."
  (message "Generating report...")
  (let* ( (inhibit-message t) )
    (sbw/org-review--write-report config (sbw/org-review--build-report config))))

(defun sbw/org-review-generate-tagged (config)
  "Generate the report described by CONFIG."
  (message "Generating report...")
  (let* ( (inhibit-message t) )
    (sbw/org-review--write-report config (sbw/org-review--build-tagged-report config))))

(defun sbw/org-review--format-date (time)
  (format-time-string "%Y-%m-%d" time))

(defun sbw/org-review--build-filename (prefix start end)
  (format "%s/%s-%s-to-%s.md"
          (sbw/org-review--report-dir)
          prefix
          (sbw/org-review--format-date start)
          (sbw/org-review--format-date end)))

(defun sbw/org-review--build-title (descr start end)
  (format "%s for %s to %s" descr (sbw/org-review--format-date start) (sbw/org-review--format-date end)))

(defun sbw/org-review-config (title org-files start end filename)
  "Return the configuration to generate a report.
TITLE, ORG-FILES, START, END and FILENAME are the report attributes."
  (sbw/ht-create
   :title     title
   :org-files org-files
   :start     start
   :end       end
   :filename  filename))

;; TODO: Should add a focus report
;; TODO: Should use time or else remove parameter
(defun sbw/org-review-config-for-weekly-report (_time)
  "Return the configuration to generate a weekly report."
  (let* ( (end-date (sbw/time-from-org-string "Mon"))
          (start    (sbw/time-adjust-by end-date -7))
          (end      (sbw/time-adjust-by end-date 0)) )
    (sbw/org-review-config
     (sbw/org-review--build-title "Weekly report" start end)
     (sbw/ht-get sbw/org-config :all-projects)
     start
     end
     (sbw/org-review--build-filename "weekly-report" start end))))

(defvar sbw/org-review-sprint-end-date
  (sbw/time-from-org-string "2023-01-13")
  "The sprint end date.")

(defvar sbw/org-review-sprint-duration-in-days
  14
  "The duration in days of a sprint.")

(defun sbw/org-review--next-sprint-end-date (time)
  (let* ( (days-past-first-end (- (time-to-number-of-days time) 1 (time-to-number-of-days sbw/org-review-sprint-end-date)))
          (sprints-elapsed     (max 0 (ceiling (/ days-past-first-end sbw/org-review-sprint-duration-in-days)))) )
    (sbw/time-adjust-by sbw/org-review-sprint-end-date (* sprints-elapsed sbw/org-review-sprint-duration-in-days))))

(defun sbw/org-review-config-for-sprint-report (time)
  "Return the configuration to generate a sprint report as at TIME."
  (let* ( (end   (sbw/org-review--next-sprint-end-date time))
          (start (sbw/time-adjust-by end (* -1 sbw/org-review-sprint-duration-in-days))) )
    (sbw/org-review-config
     (sbw/org-review--build-title "Sprint report" start end)
     (sbw/ht-get sbw/org-config :all-projects)
     start
     end
     (sbw/org-review--build-filename "sprint-report" start end))))

(defun sbw/org-review-config-for-monthly-report (time)
  "Return the configuration to generate a monthly report for the month of TIME."
  (let* ( (curr-month (sbw/time-decompose time))
          (last-day   (calendar-last-day-of-month (sbw/ht-get curr-month :month) (sbw/ht-get curr-month :year)))
          (start      (sbw/time-compose (sbw/ht-merge curr-month (sbw/ht-create :day 1))))
          (end        (sbw/time-compose (sbw/ht-merge curr-month (sbw/ht-create :day last-day)))) )
    (sbw/org-review-config
     (sbw/org-review--build-title "Monthly report" start end)
     (sbw/ht-get sbw/org-config :all-projects)
     start
     end
     (sbw/org-review--build-filename "monthly-report" start end))))

(defun sbw/org-review-config-for-period ()
  "Return the configuration for a period specified interactively by the user."
  (interactive)
  (let* ( (prompt-for-date (lambda (prompt) (org-read-date nil :to-time nil prompt)))
          (start           (funcall prompt-for-date "Enter start"))
          (end             (funcall prompt-for-date "Enter end")) )
    (sbw/org-review-config
     (sbw/org-review--build-title "Report" start end)
     (sbw/ht-get sbw/org-config :all-projects)
     start
     end
     (sbw/org-review--build-filename "report" start end))))

;;
;; Current numbers of tasks
;;

(defun sbw/org-review--get-tasks-per-file ()
  (let* ((org-files (sbw/ht-get sbw/org-config :all-projects))
         (config    (sbw/ht-create :org-files org-files))
         (counts    (->> (sbw/org-review--heading-summaries config)
                         (-filter (lambda (x) (= (ht-get x :level) 2)))
                         (sbw/collect-by (lambda (y) (sbw/ht-get y :filename)))
                         (sbw/ht-map-vals (lambda (xs) (length xs)))))
         (max-count (apply 'max (ht-values counts)))
         (bar-width 40))
    (s-concat
     (sbw/org-review--markdown-header 1 "Tasks per file")
     "| File | Task count | Bar |\n"
     "|-|-|-|\n"
     (apply 's-concat
            (ht-map (lambda (k v)
                      (let ((bar-len (round (* bar-width (/ (float v) max-count)))))
                        (format "| %s | %s | %s |\n"
                                k
                                (number-to-string v)
                                (make-string bar-len ?█))))
                    counts)))))

(defun sbw/org-review--write-tasks-per-file (report)
  (let* ((filename             (s-concat (sbw/org-review--report-dir) "/tasks-per-file.md"))
         (revert-without-query (list filename)))
    (f-mkdir (f-dirname filename))
    (with-temp-file filename (insert report))
    (message (format "Created '%s'" filename))
    (find-file filename)
    nil))

(defun sbw/org-review-tasks-per-file ()
  "Generate a report of tasks per Org file."
  (interactive)
  (sbw/org-review--write-tasks-per-file (sbw/org-review--get-tasks-per-file))
  (goto-char 0)
  (next-line 2)
  (org-table-align))

(provide 'sbw-org-review)
;;; sbw-org-review.el ends here
