;;; sbw-org-tech-radar-io.el --- Tech radar I/O: pandoc, files, git and the browser  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:


(require 'cl-lib)
(require 'f)
(require 'magit)
(require 'markdown-mode)
(require 's)
(require 'sbw-common-config)
(require 'sbw-org-tech-radar)
(require 'sbw-org-utils)

(defgroup sbw-org-tech-radar-io nil
  "Generating a technology radar from Org."
  :group 'tools)

(defcustom sbw/org-tech-radar-source-file (sbw/dropbox-subfolder "org/current/work/tech-radar.org")
  "Org file the tech radar is generated from."
  :type 'file
  :group 'sbw-org-tech-radar-io)

(defcustom sbw/org-tech-radar-output-file "~/Dev/my-stuff/tech-radar/tech-radar.csv"
  "CSV file the generated tech radar is written to."
  :type 'file
  :group 'sbw-org-tech-radar-io)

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

(defun sbw/org-tech-radar--write-file (filename content)
  (let* ((revert-without-query (list filename)))
    (make-directory (f-dirname filename) t)
    (with-temp-file filename
      (insert (sbw/org-tech-radar--csv-document content)))
    (message (format "Created '%s'" filename))
    (find-file filename)
    nil))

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

(provide 'sbw-org-tech-radar-io)
;;; sbw-org-tech-radar-io.el ends here
