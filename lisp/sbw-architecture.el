;;; sbw-architecture.el --- Layer map and dependency checks for the sbw modules  -*- lexical-binding: t; -*-

;;; Commentary:

;; Records which layer each lisp/sbw-*.el module belongs to and reports any
;; module that is unplaced or depends on its own or a higher layer.

;;; Code:

(require 'cl-lib)
(require 'dash)

(defconst sbw/architecture-layers
  '((:foundation    sbw-common-config sbw-value-eq)
    (:data          sbw-hash-tables)
    (:utilities     sbw-utils sbw-time sbw-multimethods sbw-misc sbw-countdown)
    (:org-core      sbw-org-utils)
    (:org-domain    sbw-org-config sbw-org-tech-radar)
    (:org-reporting sbw-org-review)
    (:org-io        sbw-org-tech-radar-io)
    (:ui            sbw-menu)
    (:bindings      sbw-bindings)
    (:startup       sbw-cosmetics sbw-cosmetics-code-style sbw-bootstrap sbw-package-list)
    (:tooling       sbw-lint sbw-snapshot sbw-architecture))
  "Layers from lowest to highest.
A module may depend only on modules in lower layers.")

(defconst sbw/architecture--definers
  '(defun defmacro defvar defconst defalias defcustom defgroup define-minor-mode cl-defun))

(defun sbw/architecture--layer-assignments (layers)
  "Return (MODULE . LAYER-INDEX) for every module placed in LAYERS."
  (-mapcat (lambda (indexed)
             (-map (lambda (module) (cons module (car indexed)))
                   (cddr indexed)))
           (-map-indexed #'cons layers)))

(defun sbw/architecture--duplicated-modules (assignments)
  "Return the modules that ASSIGNMENTS places more than once."
  (->> (-group-by #'car assignments)
       (-filter (lambda (group) (> (length (cdr group)) 1)))
       (-map #'car)))

(defun sbw/architecture--not-downward-p (assignments edge)
  "Return non-nil when EDGE is placed and does not point to a lower layer in ASSIGNMENTS."
  (let ((from (alist-get (car edge) assignments))
        (to   (alist-get (cdr edge) assignments)))
    (and from to
         (not (eq (car edge) (cdr edge)))
         (>= to from))))

(cl-defun sbw/architecture-violations (&key layers modules edges)
  "Return the problems in the layer map LAYERS for MODULES and dependency EDGES.
EDGES are (FROM . TO) pairs.  Each problem is a plist with a :kind."
  (let* ((assignments (sbw/architecture--layer-assignments layers))
         (assigned    (-distinct (-map #'car assignments))))
    (sort
     (append
      (-map (lambda (module) (list :kind :duplicate-assignment :module module))
            (sbw/architecture--duplicated-modules assignments))
      (-map (lambda (module) (list :kind :unassigned-module :module module))
            (-difference modules assigned))
      (-map (lambda (module) (list :kind :stale-assignment :module module))
            (-difference assigned modules))
      (-map (lambda (edge) (list :kind :dependency-not-downward :from (car edge) :to (cdr edge)))
            (-filter (lambda (edge) (sbw/architecture--not-downward-p assignments edge)) edges)))
     (lambda (a b) (string< (prin1-to-string a) (prin1-to-string b))))))

(defun sbw/architecture--defined-name (form)
  "Return the symbol defined by top-level FORM, or nil."
  (when (and (consp form)
             (memq (car form) sbw/architecture--definers)
             (or (not (eq (car form) 'defvar)) (>= (length form) 3)))
    (let ((name (cadr form)))
      (when (eq (car-safe name) 'quote)
        (setq name (cadr name)))
      (and (symbolp name) name))))

(defun sbw/architecture--symbols-in (form)
  "Return every symbol appearing anywhere in FORM."
  (cond
   ((symbolp form) (list form))
   ((consp form)   (append (sbw/architecture--symbols-in (car form))
                           (sbw/architecture--symbols-in (cdr form))))
   ((vectorp form) (-mapcat #'sbw/architecture--symbols-in (append form nil)))))

(defun sbw/architecture--required-features (form)
  "Return every feature FORM requires with a quoted symbol."
  (cond
   ((and (consp form) (eq (car form) 'require) (eq (car-safe (cadr form)) 'quote))
    (list (cadr (cadr form))))
   ((consp form)
    (append (sbw/architecture--required-features (car form))
            (sbw/architecture--required-features (cdr form))))))

(defun sbw/architecture--owners (forms-by-module)
  "Return (SYMBOL . MODULE) for each definition in FORMS-BY-MODULE."
  (-mapcat (lambda (entry)
             (->> (cdr entry)
                  (-keep #'sbw/architecture--defined-name)
                  (-map (lambda (name) (cons name (car entry))))))
           forms-by-module))

(defun sbw/architecture--edges-from (entry owners modules)
  "Return (FROM . TO) edges for module ENTRY, using OWNERS and the known MODULES."
  (let* ((from       (car entry))
         (own        (-keep #'sbw/architecture--defined-name (cdr entry)))
         (referenced (-difference (-distinct (-mapcat #'sbw/architecture--symbols-in (cdr entry))) own))
         (used       (-mapcat (lambda (symbol) (-map #'cdr (--filter (eq (car it) symbol) owners)))
                              referenced))
         (required   (-intersection (-mapcat #'sbw/architecture--required-features (cdr entry)) modules)))
    (->> (append used required)
         (-remove (lambda (to) (eq to from)))
         (-map (lambda (to) (cons from to))))))

(cl-defun sbw/architecture-edges (&key forms-by-module)
  "Return the sorted, distinct (FROM . TO) dependencies among FORMS-BY-MODULE.
FORMS-BY-MODULE is an alist of (MODULE . TOP-LEVEL-FORMS).  A module depends on
another when it uses a symbol the other defines, or requires it."
  (let ((owners  (sbw/architecture--owners forms-by-module))
        (modules (-map #'car forms-by-module)))
    (->> forms-by-module
         (-mapcat (lambda (entry) (sbw/architecture--edges-from entry owners modules)))
         (-distinct)
         (-sort (lambda (a b) (string< (prin1-to-string a) (prin1-to-string b)))))))

(defun sbw/architecture-read-forms (file)
  "Return the top-level forms in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((forms nil))
      (goto-char (point-min))
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun sbw/architecture-check ()
  "Return the architecture violations among the sbw modules in `sbw/lisp-path'."
  (let ((forms-by-module (-map (lambda (file)
                                 (cons (intern (file-name-base file))
                                       (sbw/architecture-read-forms file)))
                               (directory-files sbw/lisp-path t "^sbw-.*\\.el$"))))
    (sbw/architecture-violations
     :layers  sbw/architecture-layers
     :modules (-map #'car forms-by-module)
     :edges   (sbw/architecture-edges :forms-by-module forms-by-module))))

(provide 'sbw-architecture)
;;; sbw-architecture.el ends here
