;;; sbw-snapshot.el --- Render Emacs state as stable text for golden snapshots  -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure functions that render Emacs state as sorted, stable text.

;;; Code:

(require 'seq)
(require 'subr-x)

(defun sbw/snapshot-render-binding (binding)
  (cond
   ((null binding) "nil")
   ((symbolp binding) (symbol-name binding))
   ((or (stringp binding) (vectorp binding)) (format "<macro %S>" binding))
   (t "<anonymous>")))

(defun sbw/snapshot--resolve-keymap (binding)
  (if (and (symbolp binding) (fboundp binding) (keymapp (symbol-function binding)))
      (symbol-function binding)
    binding))

(defun sbw/snapshot--event-description (event)
  (if (consp event)
      (format "%S" event)
    (key-description (vector event))))

(defun sbw/snapshot--keymap-lines (keymap prefix ancestors)
  (let ((lines nil))
    (map-keymap
     (lambda (event binding)
       (let* ((key      (string-join (delq nil (list prefix (sbw/snapshot--event-description event))) " "))
              (resolved (sbw/snapshot--resolve-keymap binding)))
         (cond
          ((memq resolved ancestors)
           (push (format "%s -> <cycle>" key) lines))
          ((keymapp resolved)
           (setq lines (append (sbw/snapshot--keymap-lines resolved key (cons resolved ancestors)) lines)))
          (t
           (push (format "%s -> %s" key (sbw/snapshot-render-binding binding)) lines)))))
     keymap)
    lines))

(defun sbw/snapshot-render-keymap (keymap)
  (sort (sbw/snapshot--keymap-lines keymap nil (list keymap)) #'string<))

(defun sbw/snapshot-render-hook (hook value)
  (let ((functions (if (and (listp value) (not (functionp value))) value (list value))))
    (string-join (cons (format "%s:" hook) (mapcar #'sbw/snapshot-render-binding functions)) " ")))

(defun sbw/snapshot-render-section (title lines)
  (format "== %s ==\n%s" title (mapconcat (lambda (line) (concat line "\n")) lines "")))

(defun sbw/snapshot-render-variable (name value)
  (format "%s = %s" name (if (and (functionp value) (not (symbolp value)))
                              "<anonymous>"
                            (format "%S" value))))

(defun sbw/snapshot-normalise-paths (text root)
  (string-replace (directory-file-name root) "<ROOT>" text))

(provide 'sbw-snapshot)
;;; sbw-snapshot.el ends here
