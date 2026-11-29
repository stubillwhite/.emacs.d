;;; sbw-org-tech-radar.el --- Generating a technology radar from Org  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:


(require 'cl-lib)
(require 'magit)
(require 'markdown-mode)
(require 'org)
(require 'sbw-common-config)
(require 'sbw-org-utils)
(require 's)

(defgroup sbw-org-tech-radar nil
  "Generating a technology radar from Org."
  :group 'tools)

(defcustom sbw/org-tech-radar-source-file (sbw/dropbox-subfolder "org/current/work/tech-radar.org")
  "Org file the tech radar is generated from."
  :type 'file
  :group 'sbw-org-tech-radar)

(defcustom sbw/org-tech-radar-output-file "~/Dev/my-stuff/tech-radar/tech-radar.csv"
  "CSV file the generated tech radar is written to."
  :type 'file
  :group 'sbw-org-tech-radar)

(defun sbw/org-tech-radar--to-markdown (text)
  (let* ((input-buffer     "tmp.md")
         (output-buffer    "markdown-fragment")
         (markdown-command (concat "pandoc --from=gfm --to=html --standalone")))
    (with-temp-buffer input-buffer
      (insert text)
      (markdown output-buffer)
      (with-current-buffer output-buffer
        (->> (buffer-string)
             (s-split "\n")
             (-drop-while (lambda (x) (not (s-match "<body>" x))))
             (-drop 1)
             (-take-while (lambda (x) (not (s-match "</body>" x))))
             (-map 's-trim)
             (s-join " "))))))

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

(defun sbw/org-tech-radar--summary-comparator (a b)
  (-let* (((&hash :category a-category :state a-state :heading a-heading) a)
          ((&hash :category b-category :state b-state :heading b-heading) b)
          (a-state-idx (-elem-index a-state org-todo-keywords-1))
          (b-state-idx (-elem-index b-state org-todo-keywords-1)))
    (cond
     ((< a-state-idx b-state-idx) t)
     ((and (= a-state-idx b-state-idx) (string< a-category b-category)) t)
     ((and (= a-state-idx b-state-idx) (string= a-category b-category) (string< a-heading b-heading)) t))))

(defun sbw/org-tech-radar--csv-document (content)
  (concat (s-join "," '("name" "ring" "quadrant" "isNew" "description")) "\n" content))

(defun sbw/org-tech-radar--write-file (filename content)
  (let* ((revert-without-query (list filename)))
    (f-mkdir (f-dirname filename))
    (with-temp-file filename
      (insert (sbw/org-tech-radar--csv-document content)))
    (message (format "Created '%s'" filename))
    (find-file filename)
    nil))

(cl-defun sbw/org-tech-radar-summaries->csv (summaries &key render-markdown)
  (->> summaries
       (-filter (lambda (x) (sbw/ht-get x :state)))
       (-sort 'sbw/org-tech-radar--summary-comparator)
       (-map (lambda (x) (sbw/org-tech-radar--to-csv x :render-markdown render-markdown)))
       (s-join "\n")
       (s-append "\n")))

(defun sbw/org-tech-radar-generate-tech-radar (filename)
  (sbw/org-tech-radar-summaries->csv
   (sbw/org-utils-heading-summaries-for-file filename)
   :render-markdown #'sbw/org-tech-radar--to-markdown))

(defun sbw/org-tech-radar-generate ()
  "Generate the tech radar CSV from the Org source."
  (interactive)
  (message "Generating tech radar")
  (->> sbw/org-tech-radar-source-file
       (sbw/org-tech-radar-generate-tech-radar)
       (sbw/org-tech-radar--write-file sbw/org-tech-radar-output-file)))

(defun sbw/org-tech-radar-commit ()
  "Commit and push the tech radar if it has changed."
  (interactive)
  (let* ((default-directory (file-name-directory (expand-file-name sbw/org-tech-radar-output-file))))
    (when (magit-anything-modified-p)
      (message "Tech radar has changed; committing and pushing changes")
      (magit-run-git "commit" "-am" "Update tech radar")
      (magit-run-git "push"))))

(defun sbw/org-tech-radar-open ()
  "Open the published tech radar in the browser."
  (interactive)
  (message "Opening tech radar")
  (shell-command "open 'https://radar.thoughtworks.com/?documentId=https%3A%2F%2Fraw.githubusercontent.com%2Fstubillwhite%2Ftech-radar%2Fmain%2Ftech-radar.csv'"))

(defun sbw/org-tech-radar-regenerate-and-open ()
  "Regenerate the tech radar, commit and push it, then open it."
  (interactive)
  (sbw/org-tech-radar-generate)
  (sbw/org-tech-radar-commit)
  (sbw/org-tech-radar-open))

(provide 'sbw-org-tech-radar)
;;; sbw-org-tech-radar.el ends here
