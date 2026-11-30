;;; sbw-org-tech-radar.el --- Generating a technology radar from Org  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:


(require 'cl-lib)
(require 'dash)
(require 's)
(require 'sbw-hash-tables)

(defvar org-todo-keywords-1)

(cl-defun sbw/org-tech-radar--extract-description (raw-text &key render-markdown)
  (->> raw-text
       (s-split "\n")
       (-drop-while (lambda (x) (not (s-match "#\\+begin_src markdown" x))))
       (-drop 1)
       (-take-while (lambda (x) (not (s-match "#\\+end_src" x))))
       (s-join "\n")
       (funcall render-markdown)))

(cl-defun sbw/org-tech-radar--to-csv (org-heading &key render-markdown)
  (-let* (((&hash :category category :state state :heading heading :raw-text raw-text) org-heading)
          (is-new      "false")
          (description (sbw/org-tech-radar--extract-description raw-text :render-markdown render-markdown)))
    (->> (list heading state category is-new description)
         (-map (lambda (s) (s-replace-all `(("\"" . "\"\"")) s)))
         (s-join "\",\"")
         (s-append "\"")
         (s-prepend "\""))))

(defun sbw/org-tech-radar--state-index (state)
  (or (-elem-index state org-todo-keywords-1)
      (length org-todo-keywords-1)))

(defun sbw/org-tech-radar--summary-comparator (a b)
  (-let* (((&hash :category a-category :state a-state :heading a-heading) a)
          ((&hash :category b-category :state b-state :heading b-heading) b)
          (a-state-idx (sbw/org-tech-radar--state-index a-state))
          (b-state-idx (sbw/org-tech-radar--state-index b-state)))
    (cond
     ((< a-state-idx b-state-idx) t)
     ((and (= a-state-idx b-state-idx) (string< a-category b-category)) t)
     ((and (= a-state-idx b-state-idx) (string= a-category b-category) (string< a-heading b-heading)) t))))

(defun sbw/org-tech-radar--csv-document (content)
  (concat (s-join "," '("name" "ring" "quadrant" "isNew" "description")) "\n" content))

(cl-defun sbw/org-tech-radar-summaries->csv (summaries &key render-markdown)
  (->> summaries
       (-filter (lambda (x) (sbw/ht-get x :state)))
       (-sort 'sbw/org-tech-radar--summary-comparator)
       (-map (lambda (x) (sbw/org-tech-radar--to-csv x :render-markdown render-markdown)))
       (s-join "\n")
       (s-append "\n")))

(provide 'sbw-org-tech-radar)
;;; sbw-org-tech-radar.el ends here
