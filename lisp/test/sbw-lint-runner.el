;;; sbw-lint-runner.el --- Run byte-compile and checkdoc over lisp/sbw-*.el and apply the baseline  -*- lexical-binding: t; -*-

(load-file (expand-file-name "sbw-test-runner.el" (file-name-directory (or load-file-name buffer-file-name))))

(require 'bytecomp)
(require 'checkdoc)
(require 'f)
(require 'sbw-lint)

(defconst sbw/lint-runner--baseline-file (concat sbw/test-runner--root "lint-baseline.txt"))
(defconst sbw/lint-runner--compile-log-buffer "*Compile-Log*")
(defconst sbw/lint-runner--checkdoc-buffer "*sbw-lint-checkdoc*")

(defun sbw/lint-runner--lisp-files ()
  (directory-files sbw/lisp-path t "^sbw-.*\\.el$"))

(defun sbw/lint-runner--buffer-text-and-kill (buffer-name)
  (if (get-buffer buffer-name)
      (prog1 (with-current-buffer buffer-name (buffer-string))
        (kill-buffer buffer-name))
    ""))

(defun sbw/lint-runner--bytecomp-findings (file)
  (let* ((byte-compile-dest-file-function
          (lambda (_) (concat (make-temp-file "sbw-lint" t) "/out.elc"))))
    (sbw/lint-runner--buffer-text-and-kill sbw/lint-runner--compile-log-buffer)
    (byte-compile-file file)
    (sbw/lint-parse-bytecomp-log
     (sbw/lint-runner--buffer-text-and-kill sbw/lint-runner--compile-log-buffer))))

(defun sbw/lint-runner--checkdoc-findings (file)
  (let* ((checkdoc-diagnostic-buffer     sbw/lint-runner--checkdoc-buffer)
         (checkdoc-force-docstrings-flag nil))
    (sbw/lint-runner--buffer-text-and-kill sbw/lint-runner--checkdoc-buffer)
    (with-current-buffer (find-file-noselect file)
      (checkdoc-current-buffer t))
    (sbw/lint-parse-checkdoc-log
     (sbw/lint-runner--buffer-text-and-kill sbw/lint-runner--checkdoc-buffer))))

(defun sbw/lint-runner--findings ()
  (->> (sbw/lint-runner--lisp-files)
       (-mapcat (lambda (file)
                  (append (sbw/lint-runner--bytecomp-findings file)
                          (sbw/lint-runner--checkdoc-findings file))))
       (-sort #'string<)))

(defun sbw/lint-runner--read-baseline ()
  (if (file-exists-p sbw/lint-runner--baseline-file)
      (-remove #'s-blank? (s-split "\n" (f-read-text sbw/lint-runner--baseline-file)))
    nil))

(defun sbw/lint-runner--print-section (heading entries)
  (when entries
    (princ (format "%s (%d)\n%s\n\n" heading (length entries) (s-join "\n" (-map (lambda (x) (concat "  " x)) entries))))))

(defun sbw/lint-runner-update-baseline ()
  (let* ((findings (sbw/lint-runner--findings)))
    (f-write-text (concat (s-join "\n" findings) "\n") 'utf-8 sbw/lint-runner--baseline-file)
    (princ (format "Wrote %d findings to %s\n" (length findings) sbw/lint-runner--baseline-file))))

(defun sbw/lint-runner-check ()
  (let* ((result (sbw/lint-ratchet :findings (sbw/lint-runner--findings)
                                   :baseline (sbw/lint-runner--read-baseline))))
    (sbw/lint-runner--print-section "New findings, fix them" (sbw/ht-get result :new))
    (sbw/lint-runner--print-section "Baseline entries no longer found, run make check-baseline to remove them" (sbw/ht-get result :stale))
    (if (sbw/lint-ratchet-passed? result)
        (princ "Lint OK\n")
      (kill-emacs 1))))
