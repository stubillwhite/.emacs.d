;;; sbw-time.el --- Time helpers  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'sbw-hash-tables)

(defun sbw/time-decompose (time)
  "Return TIME in the form of a hash-table of fields.
The keys are :second :minute :hour :day :month :year :weekday
:daylight-saving :timezone."
  (apply 'sbw/ht-create
    (apply '-concat
      (-zip-with
        'list
        (list :second :minute :hour :day :month :year :weekday :daylight-saving :timezone)
        (decode-time time)))))

(defun sbw/time-compose (decomposed)
  "Return the time represented by DECOMPOSED."
  (apply 'encode-time
    (-reduce-from
      (lambda (acc x) (cons (gethash x decomposed) acc))
      '()
      (list :timezone :daylight-saving :weekday :year :month :day :hour :minute :second))))

(defun sbw/time--retain-fields (time fields-to-retain)
  (-let* ( (epoch-time (seconds-to-time 0)) )
    (compose
      (sbw/ht-merge
        (decompose epoch-time)
        (sbw/ht-select-keys (decompose time) fields-to-retain)))))

(defun sbw/time-as-date-only (time)
  "Return TIME with just the date set and the time zeroed out."
  (-retain-fields time (list :day :month :year :weekday :daylight-saving :timezone)))

(defun sbw/time-as-time-only (time)
  "Return TIME with just the time set and the date zeroed out."
  (-retain-fields time (list :second :minute :hour :timezone)))

(defun sbw/time-adjust-by (time days)
  "Return TIME adjusted by DAYS."
  (days-to-time (+ (time-to-number-of-days time) days)))

(defun sbw/time-max (t1 t2)
  "Return the maximum of T1 and T2."
  (if (time-less-p t1 t2) t2 t1))

(defun sbw/time-min (t1 t2)
  "Return the minimum of T1 and T2."
  (if (time-less-p t1 t2) t1 t2))

(defun sbw/time-sum (t1 t2)
  "Return the sum of T1 and T2."
  (seconds-to-time (+ (time-to-seconds t1) (time-to-seconds t2))))

(defun sbw/time-from-org-string (s)
  "Return the time parsed from the `org-mode' string S."
  (->> s
       (org-read-date nil nil)
       (parse-time-string)
       (-map (lambda (x) (if x x 0)))
       (apply 'encode-time)))

(provide 'sbw-time)
;;; sbw-time.el ends here
