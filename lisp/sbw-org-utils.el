;;; sbw-org-utils.el --- Navigating and interrogating org-mode headings programatically  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:


(require 'org)

(defun sbw/org-utils-heading-points-for-current-buffer ()
  "Return all the points of the headings in the current `org-mode' buffer."
  (let ((points nil))
    (save-excursion
      (outline-show-all)
      (goto-char (point-max))
      (setq points
            (-unfold
             (lambda (x) (when (outline-previous-heading) (cons (point) x)))
             :unused-seed))
      (org-overview))
    (reverse points)))

(defun sbw/org-utils--replace-urls-with-descriptions (s)
  "Replace `org-mode' bracket links in S with their descriptions."
  (let ((str s))
    (while (string-match org-link-bracket-re str)
      (let* ((full-match (match-string 0 str))
             (replacement (org-link-display-format full-match)))
        (setq str (replace-match replacement nil t str))))
    str))

(defun sbw/org-utils--extract-string (x)
  (when x
    (sbw/org-utils--replace-urls-with-descriptions (substring-no-properties x))))

(defun sbw/org-utils--parse-archived-tags (archived-tags-string)
  "Parse ARCHIVED-TAGS-STRING such as :tag1:tag2: into a list of tag strings."
  (when archived-tags-string
    (->> archived-tags-string
         (s-split ":")
         (-filter (lambda (x) (not (s-blank? x))))
         (-map 'sbw/org-utils--extract-string))))

(defun sbw/org-utils--extract-timestamp (x)
  (when x
    (date-to-time x)))

(defun sbw/org-utils--entry-text-at-point (x)
  (save-excursion
    (goto-char x)
    (buffer-substring-no-properties (org-entry-beginning-position) (org-entry-end-position))))

(defconst sbw/org-utils--org-clock-line-re
  (let* ( (re-datetime "\\(\\[.*?\\]\\)")
          (re-elapsed  "\\([0-9]+:[0-9]\\)") )
    (format "%s %s--%s[ \t]+=>[ \t]+%s" org-clock-string
                      re-datetime
                      re-datetime
                      re-elapsed))
  "Matches a line of clocked `org-mode' time.")

(defun sbw/org-utils--clock-table-entries ()
  (->> (sbw/org-utils--entry-text-at-point (point))
       (s-split "\n")
       (-filter (lambda (x) (s-match sbw/org-utils--org-clock-line-re x)))))

(defun sbw/org-utils--extract-clock-table-entry (s)
  (-let* ( (match (s-match sbw/org-utils--org-clock-line-re s)) )
    (when match
      (format "%s--%s" (nth 1 match) (nth 2 match)))))

(defun sbw/org-utils--extract-clock ()
  (->> (sbw/org-utils--clock-table-entries)
       (-map 'sbw/org-utils--extract-clock-table-entry)))

(defun sbw/org-utils-heading-summary-at-point (x)
  "Return a summary of the org heading at point X."
  (let* ((summary (sbw/ht-create)))
    (save-excursion
      (goto-char x)
      (puthash :filename       (buffer-file-name) summary)
      (puthash :point          x summary)
      (puthash :category       (sbw/org-utils--extract-string (org-entry-get-with-inheritance "CATEGORY")) summary)
      (puthash :state          (sbw/org-utils--extract-string (org-get-todo-state)) summary)
      (puthash :tags           (or (-map (lambda (x) (sbw/org-utils--extract-string x)) (org-get-tags)) '()) summary)
      (puthash :archived-tags  (or (sbw/org-utils--parse-archived-tags (cdr (assoc "ARCHIVED-TAGS" (org-entry-properties)))) '()) summary)
      (puthash :heading        (sbw/org-utils--extract-string (org-get-heading nil t)) summary)
      (puthash :level          (funcall outline-level) summary)
      (puthash :clock          (sbw/org-utils--extract-clock) summary)
      (puthash :raw-text       (sbw/org-utils--entry-text-at-point (point)) summary)
      (puthash :closed         (sbw/org-utils--extract-timestamp (cdr (assoc "CLOSED" (org-entry-properties)))) summary))
    summary))

(defun sbw/org-utils-heading-summaries-for-file (fnam)
  "Return summaries for all the headings in file FNAM."
  (set-buffer (find-file-noselect fnam))
  (-map 'sbw/org-utils-heading-summary-at-point (sbw/org-utils-heading-points-for-current-buffer)))

(declare-function org-agenda-check-no-diary "org-agenda")
(declare-function org-agenda-error "org-agenda")
(defvar org-agenda-undo-list)
(defvar org-agenda-allow-remote-undo)

(defun sbw/org-agenda-apply-to-headline (f)
  "Apply F to the current headline in an agenda buffer."
  ;; Based on org-agenda-set-property
  (org-agenda-check-no-diary)
  (let* ((ret-val  nil)
         (hdmarker (or (org-get-at-bol 'org-hd-marker)
                       (org-agenda-error)))
         (buffer (marker-buffer hdmarker))
         (pos (marker-position hdmarker))
         (inhibit-read-only t))
    (org-with-remote-undo buffer
      (setq ret-val
            (with-current-buffer buffer
              (widen)
              (goto-char pos)
              (org-fold-show-context 'agenda)
              (funcall f))))
    ret-val))

(defun sbw/org-get-property (prop)
  "Return the value of property PROP on the current headline.
Works whether or not the agenda is active."
  (interactive)
  (if (eq major-mode 'org-agenda-mode)
      (sbw/org-agenda-apply-to-headline (lambda () (org-entry-get (point) prop)))
    (org-entry-get (point) prop)))

(provide 'sbw-org-utils)
;;; sbw-org-utils.el ends here
