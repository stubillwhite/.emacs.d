;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'sbw-org-config)

(defvar org-agenda-files)
(defvar org-default-notes-file)
(defvar org-refile-targets)
(defvar org-agenda-custom-commands)
(defvar org-agenda-remove-tags)
(defvar org-agenda-prefix-format)
(defvar browse-url-browser-function)

(defconst sbw-org-config-test--files
  (list "current/work/alpha.org"
        "current/work/beta.org"
        "current/personal/gamma.org"
        "current/non-project/misc.org"
        "archive/work/old.org"
        "current/work/notes.txt"))

(defmacro sbw-org-config-test--with-tree (&rest body)
  `(let* ( (root                   (make-temp-file "sbw-org-config-test" t))
           (org-directory          root)
           (org-agenda-files       nil)
           (org-default-notes-file nil)
           (org-refile-targets     nil)
           (sbw/org-config         nil) )
     (unwind-protect
         (progn
           (dolist (file sbw-org-config-test--files)
             (let* ( (path (concat root "/" file)) )
               (make-directory (file-name-directory path) t)
               (write-region "" nil path)))
           (setq sbw/org-config (sbw/org-config--find-and-index-projects))
           ,@body)
       (delete-directory root t))))

(defun sbw-org-config-test--paths (&rest relative)
  (-map (lambda (x) (concat org-directory "/" x)) relative))

(defun sbw-org-config-test--sorted (xs)
  (sort (copy-sequence xs) #'string<))

;; --strip-suffix

(ert-deftest sbw/org-config-strip-suffix-given-matching-suffix-then-removes-it ()
  (should (equal (sbw/org-config--strip-suffix ".org" "project.org") "project")))

(ert-deftest sbw/org-config-strip-suffix-given-no-matching-suffix-then-unchanged ()
  (should (equal (sbw/org-config--strip-suffix ".org" "project.txt") "project.txt")))

(ert-deftest sbw/org-config-strip-suffix-given-repeated-suffix-then-removes-only-one ()
  (should (equal (sbw/org-config--strip-suffix ".org" "a.org.org") "a.org")))

(ert-deftest sbw/org-config-strip-suffix-given-whole-string-is-the-suffix-then-empty ()
  (should (equal (sbw/org-config--strip-suffix ".org" ".org") "")))

(ert-deftest sbw/org-config-strip-suffix-given-empty-suffix-then-unchanged ()
  (should (equal (sbw/org-config--strip-suffix "" "project") "project")))

;; --title

(ert-deftest sbw/org-config-title-then-underlines-the-title-with-dashes-of-equal-length-between-blank-lines ()
  (should (equal (sbw/org-config--title "Tags - today") "\nTags - today\n------------\n")))

;; project-attributes

(ert-deftest sbw/org-config-project-attributes-given-three-tier-path-then-workflow-category-and-project-file-name ()
  (let* ( (org-directory "/org")
          (attributes    (sbw/org-config-project-attributes "/org/current/work/alpha.org")) )
    (should (equal (sbw/ht-get attributes :workflow) "current"))
    (should (equal (sbw/ht-get attributes :category) "work"))
    (should (equal (sbw/ht-get attributes :project) "alpha.org"))))

(ert-deftest sbw/org-config-project-attributes-given-file-directly-under-a-workflow-then-file-name-is-taken-as-the-category ()
  (let* ( (org-directory "/org")
          (attributes    (sbw/org-config-project-attributes "/org/current/alpha.org")) )
    (should (equal (sbw/ht-get attributes :workflow) "current"))
    (should (equal (sbw/ht-get attributes :category) "alpha.org"))
    (should (null (sbw/ht-get attributes :project)))))

(ert-deftest sbw/org-config-project-attributes-given-deeper-path-then-ignores-the-extra-levels ()
  (let* ( (org-directory "/org")
          (attributes    (sbw/org-config-project-attributes "/org/current/work/sub/alpha.org")) )
    (should (equal (sbw/ht-get attributes :project) "sub"))))

;; --build-index

(ert-deftest sbw/org-config-build-index-given-projects-then-nests-them-by-workflow-then-category ()
  (let* ( (org-directory "/org")
          (index (sbw/org-config--build-index
                  (list "/org/current/work/a.org" "/org/current/work/b.org" "/org/archive/work/c.org"))) )
    (should (equal (sbw-org-config-test--sorted (sbw/ht-keys index)) (list "archive" "current")))
    (should (equal (sbw-org-config-test--sorted (sbw/ht-get-in index (list "current" "work")))
                   (list "/org/current/work/a.org" "/org/current/work/b.org")))
    (should (equal (sbw/ht-get-in index (list "archive" "work")) (list "/org/archive/work/c.org")))))

(ert-deftest sbw/org-config-build-index-given-no-projects-then-empty-index ()
  (should (null (sbw/ht-keys (sbw/org-config--build-index nil)))))

;; --find-and-index-projects

(ert-deftest sbw/org-config-find-and-index-projects-then-finds-only-org-files-recursively-and-selects-all-of-them ()
  (sbw-org-config-test--with-tree
   (let* ( (all (sbw-org-config-test--paths "archive/work/old.org" "current/non-project/misc.org"
                                            "current/personal/gamma.org" "current/work/alpha.org" "current/work/beta.org")) )
     (should (equal (sbw-org-config-test--sorted (sbw/ht-get sbw/org-config :all-projects)) all))
     (should (equal (sbw-org-config-test--sorted (sbw/ht-get sbw/org-config :selected-projects)) all))
     (should (null (sbw/ht-get sbw/org-config :selected-workflows)))
     (should (null (sbw/ht-get sbw/org-config :selected-categories))))))

;; workflows, categories, projects

(ert-deftest sbw/org-config-workflows-then-top-level-directories-containing-org-files ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw-org-config-test--sorted (sbw/org-config-workflows)) (list "archive" "current")))))

(ert-deftest sbw/org-config-categories-then-distinct-categories-across-all-workflows ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw-org-config-test--sorted (sbw/org-config-categories)) (list "non-project" "personal" "work")))))

(ert-deftest sbw/org-config-projects-given-nil-nil-then-every-project ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw-org-config-test--sorted (sbw/org-config-projects nil nil))
                  (sbw-org-config-test--sorted (sbw/ht-get sbw/org-config :all-projects))))))

(ert-deftest sbw/org-config-projects-given-workflow-and-category-then-only-matching-projects ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw-org-config-test--sorted (sbw/org-config-projects (list "current") (list "work")))
                  (sbw-org-config-test--paths "current/work/alpha.org" "current/work/beta.org")))))

(ert-deftest sbw/org-config-projects-given-only-workflows-then-all-categories-of-those-workflows ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw-org-config-test--sorted (sbw/org-config-projects (list "archive") nil))
                  (sbw-org-config-test--paths "archive/work/old.org")))))

(ert-deftest sbw/org-config-projects-given-only-categories-then-that-category-across-workflows ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw-org-config-test--sorted (sbw/org-config-projects nil (list "work")))
                  (sbw-org-config-test--paths "archive/work/old.org" "current/work/alpha.org" "current/work/beta.org")))))

(ert-deftest sbw/org-config-projects-given-unknown-workflow-then-nothing ()
  (sbw-org-config-test--with-tree
   (should (null (sbw/org-config-projects (list "nonexistent") nil)))))

(ert-deftest sbw/org-config-projects-by-name-given-names-then-matches-on-file-name-including-extension ()
  (sbw-org-config-test--with-tree
   (should (equal (sbw/org-config-projects-by-name (list "alpha.org"))
                  (sbw-org-config-test--paths "current/work/alpha.org")))
   (should (null (sbw/org-config-projects-by-name (list "alpha"))))))

;; initialise and load-time behaviour

(ert-deftest sbw/org-config-initialise-then-scans-the-tree-and-applies-the-default-selection ()
  (sbw-org-config-test--with-tree
   (setq sbw/org-config nil)
   (sbw/org-config-initialise)
   (should (equal (sbw-org-config-test--sorted (sbw/ht-get sbw/org-config :all-projects))
                  (sbw-org-config-test--paths "archive/work/old.org" "current/non-project/misc.org"
                                              "current/personal/gamma.org" "current/work/alpha.org" "current/work/beta.org")))
   (should (equal (sbw/ht-get sbw/org-config :selected-workflows) ["current"]))
   (should (equal (sbw-org-config-test--sorted org-agenda-files)
                  (sbw-org-config-test--paths "current/personal/gamma.org" "current/work/alpha.org" "current/work/beta.org")))
   (should (equal org-default-notes-file (concat org-directory "/incoming.org")))))

(ert-deftest sbw/org-config-loading-the-module-then-does-not-scan-the-filesystem-so-importing-it-has-no-side-effects ()
  (sbw-org-config-test--with-tree
   (let* ( (scans 0)
           (org-agenda-custom-commands org-agenda-custom-commands)
           (org-agenda-remove-tags     org-agenda-remove-tags)
           (org-agenda-prefix-format   org-agenda-prefix-format)
           (browse-url-browser-function browse-url-browser-function) )
     (cl-letf ( ((symbol-function 'f-entries) (lambda (&rest _) (setq scans (1+ scans)) nil)) )
       (load (concat sbw/lisp-path "/sbw-org-config.el") nil t))
     (should (= scans 0)))))

;; select, default, with-selection

(ert-deftest sbw/org-config-select-then-records-selection-and-points-org-at-the-selected-files ()
  (sbw-org-config-test--with-tree
   (sbw/org-config-select (list "current") (list "personal"))
   (let* ( (selected (sbw-org-config-test--paths "current/personal/gamma.org")) )
     (should (equal (sbw/ht-get sbw/org-config :selected-workflows) (list "current")))
     (should (equal (sbw/ht-get sbw/org-config :selected-categories) (list "personal")))
     (should (equal (sbw/ht-get sbw/org-config :selected-projects) selected))
     (should (equal org-agenda-files selected))
     (should (equal org-default-notes-file (concat org-directory "/incoming.org")))
     (should (equal org-refile-targets '((org-agenda-files :maxlevel . 1)))))))

(ert-deftest sbw/org-config-default-then-selects-current-workflow-excluding-non-project-category ()
  (sbw-org-config-test--with-tree
   (sbw/org-config-default)
   (should (equal (sbw-org-config-test--sorted org-agenda-files)
                  (sbw-org-config-test--paths "current/personal/gamma.org" "current/work/alpha.org" "current/work/beta.org")))))

(ert-deftest sbw/org-config-with-selection-then-body-sees-the-temporary-selection-and-the-original-is-restored-afterwards ()
  (sbw-org-config-test--with-tree
   (sbw/org-config-select (list "current") (list "work"))
   (let* ( (seen nil) )
     (sbw/org-config-with-selection (list "archive") (list "work")
       (setq seen org-agenda-files))
     (should (equal seen (sbw-org-config-test--paths "archive/work/old.org")))
     (should (equal (sbw-org-config-test--sorted org-agenda-files)
                    (sbw-org-config-test--paths "current/work/alpha.org" "current/work/beta.org"))))))

(ert-deftest sbw/org-config-with-selection-then-returns-the-config-not-the-value-of-the-body ()
  (sbw-org-config-test--with-tree
   (should (eq (sbw/org-config-with-selection (list "archive") nil 'body-value) sbw/org-config))))

;; new-file

(ert-deftest sbw/org-config-new-file-then-creates-file-from-template-in-the-tiered-path-and-refreshes-the-index ()
  (sbw-org-config-test--with-tree
   (cl-letf ( ((symbol-function 'message) #'ignore) )
     (sbw/org-config-new-file "current" "work" "newproj"))
   (let* ( (path     (concat org-directory "/current/work/newproj.org"))
           (template (f-read-text (concat sbw/lisp-path "/sbw-org-config-new-file-template.org"))) )
     (should (f-exists? path))
     (should (equal (f-read-text path) (s-replace "${category}" "newproj" template)))
     (should (member path (sbw/org-config-projects (list "current") (list "work")))))))

(ert-deftest sbw/org-config-new-file-given-existing-file-then-leaves-it-untouched ()
  (sbw-org-config-test--with-tree
   (let* ( (path (concat org-directory "/current/work/alpha.org")) )
     (f-write "precious" 'utf-8 path)
     (cl-letf ( ((symbol-function 'message) #'ignore) )
       (sbw/org-config-new-file "current" "work" "alpha"))
     (should (equal (f-read-text path) "precious")))))

(ert-deftest sbw/org-config-new-file-given-new-workflow-and-category-then-creates-the-directories ()
  (sbw-org-config-test--with-tree
   (cl-letf ( ((symbol-function 'message) #'ignore) )
     (sbw/org-config-new-file "someday" "ideas" "first"))
   (should (f-exists? (concat org-directory "/someday/ideas/first.org")))
   (should (member "someday" (sbw/org-config-workflows)))))

;; browse-url dispatch

(defun sbw-org-config-test--browse-from (relative-path)
  (let* ( (calls nil) )
    (cl-letf ( ((symbol-function 'message) #'ignore)
               ((symbol-function 'sbw/is-windows?) (lambda () nil))
               ((symbol-function 'browse-url-chromium) (lambda (&rest args) (push (cons :chromium args) calls)))
               ((symbol-function 'browse-url-default-browser) (lambda (&rest args) (push (cons :default args) calls))) )
      (with-temp-buffer
        (setq buffer-file-name (concat org-directory "/" relative-path))
        (sbw/org-config-browse-url "http://example.com" t)))
    calls))

(ert-deftest sbw/org-config-browse-url-given-file-in-personal-category-then-opens-in-chromium ()
  (let* ( (org-directory "/org") )
    (should (equal (sbw-org-config-test--browse-from "current/personal/gamma.org")
                   (list (list :chromium "http://example.com" t))))))

(ert-deftest sbw/org-config-browse-url-given-file-in-any-other-category-then-opens-in-default-browser ()
  (let* ( (org-directory "/org") )
    (should (equal (sbw-org-config-test--browse-from "current/work/alpha.org")
                   (list (list :default "http://example.com" t))))))

;; agenda macros (golden expansions)

(defun sbw-org-config-test--expected-expansions ()
  (with-temp-buffer
    (insert-file-contents (concat sbw/lisp-path "/test/org-config-test/agenda-macros-expected.eld"))
    (read (current-buffer))))

(defun sbw-org-config-test--expected-expansion (name)
  (cadr (assq name (sbw-org-config-test--expected-expansions))))

(ert-deftest sbw/org-config-black-prioritised-tasks-then-expands-to-expected-agenda-command ()
  (should (equal (macroexpand '(sbw/org-config-black-prioritised-tasks "binding" "Title" (my-files)))
                 (sbw-org-config-test--expected-expansion 'black-prioritised-tasks))))

(ert-deftest sbw/org-config-white-prioritised-tasks-then-ignores-its-files-argument-and-emits-an-unevaluated-comma-form ()
  (should (equal (macroexpand '(sbw/org-config-white-prioritised-tasks "binding" "Title" (my-files)))
                 (sbw-org-config-test--expected-expansion 'white-prioritised-tasks))))

(ert-deftest sbw/org-config-agenda-then-expands-to-expected-agenda-command ()
  (should (equal (macroexpand '(sbw/org-config-agenda "binding" "Title" 7 (my-files)))
                 (sbw-org-config-test--expected-expansion 'agenda))))

(ert-deftest sbw/org-config-agenda-section-then-expands-to-expected-tags-todo-section ()
  (should (equal (macroexpand '(sbw/org-config--agenda-section "Section title" "PATTERN" (my-files)))
                 (sbw-org-config-test--expected-expansion 'agenda-section))))

(ert-deftest sbw/org-config-prioritised-tasks-then-expands-to-expected-sixteen-section-agenda-command ()
  (should (equal (macroexpand '(sbw/org-config-prioritised-tasks "binding" "Title" (my-files)))
                 (sbw-org-config-test--expected-expansion 'prioritised-tasks))))

;; registered agenda commands

(defun sbw-org-config-test--summarise-command (entry)
  (if (stringp (cdr entry))
      entry
    (let* ( (sections (nth 2 entry)) )
      (list (car entry)
            (nth 1 entry)
            (length sections)
            (cadr (assq 'org-agenda-files (nth 2 (car sections))))))))

(ert-deftest sbw/org-config-agenda-custom-commands-then-exactly-the-expected-menu-of-keys-titles-section-counts-and-file-sources ()
  (should (equal (sort (-map #'sbw-org-config-test--summarise-command org-agenda-custom-commands)
                       (lambda (a b) (string< (car a) (car b))))
                 '(("c" . "Custom agenda")
                   ("ca" . "All")
                   ("caa" "All agenda" 1 sbw/org-config-all-projects)
                   ("cat" "All tasks" 16 sbw/org-config-all-projects)
                   ("cd" . "Domain")
                   ("cdt" "Domain tasks" 16 (sbw/org-config-projects-with-flag "domain"))
                   ("cf" . "Focus area")
                   ("cft" "Focus area tasks" 16 (sbw/org-config-projects-with-flag "focus-area"))
                   ("ck" . "KD")
                   ("ckt" "KD tasks" 16 (sbw/org-config-projects ["current"] ["kd"]))
                   ("cm" . "Management")
                   ("cmt" "Management tasks" 16 (sbw/org-config-projects-with-flag "management"))
                   ("cp" . "Personal")
                   ("cpt" "Personal tasks" 16 (sbw/org-config-projects ["current"] ["personal"]))
                   ("cs" . "Selection")
                   ("csa" "selection agenda" 1 (sbw/ht-get sbw/org-config :selected-projects))
                   ("cst" "Selection tasks" 16 (sbw/ht-get sbw/org-config :selected-projects))
                   ("cw" . "Work")
                   ("cwt" "Work tasks" 16 (sbw/org-config-projects ["current"] ["work"]))
                   ("iw" . "Incubating")
                   ("iwt" "Work tasks" 16 (sbw/org-config-projects ["incubating"] ["work"]))))))

(ert-deftest sbw/org-config-agenda-custom-commands-then-all-projects-commands-reference-a-variable-that-is-never-defined ()
  (should-not (boundp 'sbw/org-config-all-projects)))

(ert-deftest sbw/org-config-agenda-custom-commands-then-every-section-of-a-tasks-command-uses-the-same-files-source ()
  (dolist (entry org-agenda-custom-commands)
    (when (and (consp (cdr entry)) (= 16 (length (nth 2 entry))))
      (let* ( (sources (-map (lambda (section) (cadr (assq 'org-agenda-files (nth 2 section)))) (nth 2 entry))) )
        (should (= 1 (length (-uniq sources))))))))

;; agenda command functions

(ert-deftest sbw/org-config-agenda-commands-then-each-opens-its-registered-agenda-key-and-clears-other-windows ()
  (let* ( (opened  nil)
          (cleared 0)
          (keys    '((sbw/org-config-agenda-selected-agenda        . "csa")
                     (sbw/org-config-agenda-selected-tasks         . "cst")
                     (sbw/org-config-agenda-work-tasks             . "cwt")
                     (sbw/org-config-agenda-kd-tasks               . "ckt")
                     (sbw/org-config-agenda-personal-tasks         . "cpt")
                     (sbw/org-config-agenda-focus-area-tasks       . "cft")
                     (sbw/org-config-agenda-domain-tasks           . "cdt")
                     (sbw/org-config-agenda-management-tasks       . "cmt")
                     (sbw/org-config-agenda-incubating-work-tasks  . "iwt"))) )
    (cl-letf ( ((symbol-function 'org-agenda) (lambda (&rest args) (push args opened)))
               ((symbol-function 'delete-other-windows) (lambda (&rest _) (setq cleared (1+ cleared)))) )
      (dolist (key keys)
        (funcall (car key))))
    (should (equal (reverse opened) (-map (lambda (key) (list nil (cdr key))) keys)))
    (should (= cleared (length keys)))
    (dolist (key keys)
      (should (consp (cdr (assoc (cdr key) org-agenda-custom-commands)))))))

(provide 'sbw-org-config-test)
