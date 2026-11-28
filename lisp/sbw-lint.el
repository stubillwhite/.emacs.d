;;; sbw-lint.el --- Compare lint findings with a baseline so only new problems fail  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:


(require 'dash)
(require 's)
(require 'sbw-hash-tables)

(defconst sbw/lint--bytecomp-line-re
  "^\\(?:.*/\\)?\\([^/:\n]+\\.el\\):[0-9]+:[0-9]+: \\(?:Warning\\|Error\\): \\(.*\\)$")

(defconst sbw/lint--checkdoc-line-re
  "^\\(?:.*/\\)?\\([^/:\n]+\\.el\\):[0-9]+: \\(.*\\)$")

(defun sbw/lint--parse-log (regexp log)
  (->> (s-split "\n" log)
       (-keep (lambda (line) (s-match regexp line)))
       (-map (lambda (match) (format "%s: %s" (nth 1 match) (nth 2 match))))))

(defun sbw/lint-parse-bytecomp-log (log)
  "Return the findings, as file-and-message strings, in the byte-compile LOG."
  (sbw/lint--parse-log sbw/lint--bytecomp-line-re log))

(defun sbw/lint-parse-checkdoc-log (log)
  "Return the findings, as file-and-message strings, in the checkdoc LOG."
  (sbw/lint--parse-log sbw/lint--checkdoc-line-re log))

(defun sbw/lint--surplus (items allowed)
  (-mapcat
   (lambda (item-and-count)
     (let* ((item  (car item-and-count))
            (extra (- (cdr item-and-count) (-count (-partial #'equal item) allowed))))
       (-repeat (max 0 extra) item)))
   (-frequencies items)))

(cl-defun sbw/lint-ratchet (&key findings baseline)
  "Return a table with the :new FINDINGS beyond BASELINE and the :stale BASELINE entries no longer found."
  (sbw/ht-create :new   (sbw/lint--surplus findings baseline)
                 :stale (sbw/lint--surplus baseline findings)))

(defun sbw/lint-ratchet-passed? (ratchet-result)
  "Return t if RATCHET-RESULT has no new findings and no stale baseline entries."
  (and (null (sbw/ht-get ratchet-result :new))
       (null (sbw/ht-get ratchet-result :stale))))

(provide 'sbw-lint)
;;; sbw-lint.el ends here
