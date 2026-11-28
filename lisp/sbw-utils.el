;;; sbw-utils.el --- General utility functions  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(defun sbw/assq-ensure-is-first (key alist)
  "Mutates associative ALIST so that the value for KEY is first."
  (let ((entry (assq key alist)))
    (setq alist (assq-delete-all key alist))
    (cons entry alist)))

(defun sbw/assq-ensure-is-last (key alist)
  "Mutates associative ALIST so that the value for KEY is last."
  (let ((entry (assq key alist)))
    (setq alist (assq-delete-all key alist))
    (append alist (list entry))))

(defun sbw/ensure-mode-has-precedence (mode)
  "Ensure that MODE has precedence over other modes."
  (sbw/assq-ensure-is-first mode minor-mode-map-alist))

(defun sbw/truncate-string (s n)
  "Return S truncated to N characters with ellipsis if truncation occurred."
  (if (> (length s) n)
    (concat (substring s 0 (- n 1)) "\u2026")
    s))

(defun sbw/open-and-switch-to-window (buf)
  "Open buffer BUF if it is not currently open and switch focus to it."
  (when (not (eq (current-buffer) buf))
    (if (get-buffer-window buf)
        (progn
          (switch-to-buffer-other-window buf))
      (progn
        (split-window-right)
        (switch-to-buffer-other-window (buffer-name))
        (switch-to-buffer buf)))))

(defun sbw/pprint-as-json (x)
  "Pretty-print object X as JSON in a temporary window."
  (let* ((tmp-buf-name "*sbw/pprint-as-json*"))
    (sbw/open-and-switch-to-window tmp-buf-name)
    (with-output-to-temp-buffer tmp-buf-name
      (->> (json-encode x)
           (replace-regexp-in-string "\\\\\"" "\"")
           (s-chop-prefix "\"")
           (s-chop-suffix "\"")
           (insert))
      (json-pretty-print-buffer))
    (json-mode)
    (use-local-map (copy-keymap json-mode-map))
    (local-set-key "q" 'delete-window)
    (message "Press 'q' to quit")))

(defun sbw/current-script-dir ()
  "Return the directory containing the script invoking this function."
  (if load-file-name (file-name-directory load-file-name) default-directory))

;; TODO Test this
;; TODO Might be replaced with s.el now?
(defun sbw/collect-by (f l)
  "Return a hash-table of lists of items, keyed by the result of (F ITEM) for each ITEM in list L."
  (-reduce-from
    (lambda (acc val)
      (let* ( (category (funcall f val))
              (curr-val (gethash category acc (list))) )
        (puthash category (cons val curr-val) acc)
        acc))
    (sbw/ht-create)
    l))

(defalias 'sbw/dec '1- "Return x minus one.")
(defalias 'sbw/inc '1+ "Return x plus one.")

(defun sbw/unfill-paragraph ()
  "Convert a multi-line paragraph into a single line."
  (interactive)
  (let* ( (fill-column (point-max)) )
    (fill-paragraph nil)))

(defun sbw/unfill-region (start end)
  "Convert the multi-line region from START to END into a single line."
  (interactive "r")
  (let* ( (fill-column (point-max)) )
    (fill-region start end nil)))

(provide 'sbw-utils)
;;; sbw-utils.el ends here
