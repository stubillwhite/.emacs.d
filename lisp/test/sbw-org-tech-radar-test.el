;; -*- lexical-binding: t; -*-
(require 'sbw-org-tech-radar)

(let* ((test-file (lambda (x) (format "%s/test/org-tech-radar-test/%s" sbw/lisp-path x)))
       (file-text (lambda (x) (f-read-text (funcall test-file x)))))

  (ert-deftest sbw/org-tech-radar-generate-tech-radar-then-expected-tech-radar ()
    "sbw/org-review-completed-tasks-generate-report then expected report"
    (let* ((filename  (funcall test-file "tech-radar.org"))
           (expected  (funcall file-text "tech-radar-expected.txt"))
           (actual    (sbw/org-tech-radar-generate-tech-radar filename)) )
      (should (string= actual expected))))
  )

;; to-markdown (shells out to pandoc)

(ert-deftest sbw/org-tech-radar-to-markdown-given-paragraphs-then-html-fragments-joined-by-single-spaces ()
  (should (equal (sbw/org-tech-radar--to-markdown "one\n\ntwo") "<p>one</p> <p>two</p>")))

(ert-deftest sbw/org-tech-radar-to-markdown-given-github-flavoured-markdown-then-rendered-as-html ()
  (should (equal (sbw/org-tech-radar--to-markdown "- a\n- b")
                 "<ul> <li>a</li> <li>b</li> </ul>")))

;; extract-description

(ert-deftest sbw/org-tech-radar-extract-description-given-markdown-src-block-then-only-the-block-contents-rendered ()
  (should (equal (sbw/org-tech-radar--extract-description
                  "before\n#+begin_src markdown\nhello\n#+end_src\nafter"
                  :render-markdown #'identity)
                 "hello")))

(ert-deftest sbw/org-tech-radar-extract-description-given-no-src-block-then-empty-string ()
  (should (equal (sbw/org-tech-radar--extract-description "just some notes" :render-markdown #'identity) "")))

(ert-deftest sbw/org-tech-radar-extract-description-given-unterminated-block-then-takes-everything-after-the-start ()
  (should (equal (sbw/org-tech-radar--extract-description "#+begin_src markdown\nhello" :render-markdown #'identity) "hello")))

(ert-deftest sbw/org-tech-radar-extract-description-given-several-blocks-then-only-the-first-is-used ()
  (should (equal (sbw/org-tech-radar--extract-description
                  "#+begin_src markdown\nfirst\n#+end_src\n#+begin_src markdown\nsecond\n#+end_src"
                  :render-markdown #'identity)
                 "first")))

;; to-csv

(defun sbw/org-tech-radar-test--heading (&rest overrides)
  (apply #'sbw/ht-create
         (append (list :category "Engineering" :state "ADOPT" :heading "engineering-adopt" :raw-text "") overrides)))

(ert-deftest sbw/org-tech-radar-to-csv-given-heading-then-name-ring-quadrant-isnew-description-all-quoted ()
  (should (equal (sbw/org-tech-radar--to-csv (sbw/org-tech-radar-test--heading) :render-markdown #'identity)
                 "\"engineering-adopt\",\"ADOPT\",\"Engineering\",\"false\",\"\"")))

(ert-deftest sbw/org-tech-radar-to-csv-given-double-quote-in-any-field-then-doubled ()
  (should (equal (sbw/org-tech-radar--to-csv (sbw/org-tech-radar-test--heading :heading "say \"hi\"") :render-markdown #'identity)
                 "\"say \"\"hi\"\"\",\"ADOPT\",\"Engineering\",\"false\",\"\"")))

(ert-deftest sbw/org-tech-radar-to-csv-given-percent-in-any-field-then-left-as-is ()
  (should (equal (sbw/org-tech-radar--to-csv (sbw/org-tech-radar-test--heading :heading "100%") :render-markdown #'identity)
                 "\"100%\",\"ADOPT\",\"Engineering\",\"false\",\"\"")))

(ert-deftest sbw/org-tech-radar-to-csv-given-comma-in-heading-then-kept-inside-the-quotes ()
  (should (equal (sbw/org-tech-radar--to-csv (sbw/org-tech-radar-test--heading :heading "a,b") :render-markdown #'identity)
                 "\"a,b\",\"ADOPT\",\"Engineering\",\"false\",\"\"")))

(ert-deftest sbw/org-tech-radar-to-csv-given-description-block-then-includes-rendered-description ()
  (should (equal (sbw/org-tech-radar--to-csv
                  (sbw/org-tech-radar-test--heading :raw-text "#+begin_src markdown\nhello\n#+end_src")
                  :render-markdown #'identity)
                 "\"engineering-adopt\",\"ADOPT\",\"Engineering\",\"false\",\"hello\"")))

;; summary-comparator

(defun sbw/org-tech-radar-test--sorted (summaries)
  (let* ( (org-todo-keywords-1 (list "ADOPT" "TRIAL" "ASSESS" "HOLD")) )
    (-map (lambda (x) (sbw/ht-get x :heading))
          (-sort #'sbw/org-tech-radar--summary-comparator summaries))))

(defun sbw/org-tech-radar-test--summary (state category heading)
  (sbw/ht-create :state state :category category :heading heading))

(ert-deftest sbw/org-tech-radar-summary-comparator-given-different-states-then-orders-by-position-in-todo-keywords-not-alphabetically ()
  (should (equal (sbw/org-tech-radar-test--sorted
                  (list (sbw/org-tech-radar-test--summary "HOLD" "A" "hold")
                        (sbw/org-tech-radar-test--summary "ADOPT" "A" "adopt")
                        (sbw/org-tech-radar-test--summary "ASSESS" "A" "assess")
                        (sbw/org-tech-radar-test--summary "TRIAL" "A" "trial")))
                 (list "adopt" "trial" "assess" "hold"))))

(ert-deftest sbw/org-tech-radar-summary-comparator-given-same-state-then-orders-by-category-then-heading ()
  (should (equal (sbw/org-tech-radar-test--sorted
                  (list (sbw/org-tech-radar-test--summary "ADOPT" "Techniques" "z")
                        (sbw/org-tech-radar-test--summary "ADOPT" "Engineering" "b")
                        (sbw/org-tech-radar-test--summary "ADOPT" "Engineering" "a")))
                 (list "a" "b" "z"))))

(ert-deftest sbw/org-tech-radar-summary-comparator-given-identical-keys-then-nil-so-neither-sorts-first ()
  (let* ( (org-todo-keywords-1 (list "ADOPT"))
          (x (sbw/org-tech-radar-test--summary "ADOPT" "A" "same")) )
    (should-not (sbw/org-tech-radar--summary-comparator x x))))

(ert-deftest sbw/org-tech-radar-summary-comparator-given-state-not-in-todo-keywords-then-signals-error ()
  (let* ( (org-todo-keywords-1 (list "ADOPT")) )
    (should-error (sbw/org-tech-radar--summary-comparator
                   (sbw/org-tech-radar-test--summary "BOGUS" "A" "a")
                   (sbw/org-tech-radar-test--summary "ADOPT" "A" "b"))
                  :type 'wrong-type-argument)))

(defun sbw/org-tech-radar-test--shout (text)
  (concat "<" (s-trim text) ">"))

(ert-deftest sbw/org-tech-radar-summaries->csv-given-fake-renderer-then-description-is-whatever-the-renderer-returns ()
  (let* ( (org-todo-keywords-1 (list "ADOPT" "TRIAL")) )
    (should (equal (sbw/org-tech-radar-summaries->csv
                    (list (sbw/org-tech-radar-test--heading :raw-text "#+begin_src markdown\nhello\n#+end_src"))
                    :render-markdown #'sbw/org-tech-radar-test--shout)
                   "\"engineering-adopt\",\"ADOPT\",\"Engineering\",\"false\",\"<hello>\"\n"))))

(ert-deftest sbw/org-tech-radar-summaries->csv-given-headings-without-a-state-then-they-are-left-out ()
  (let* ( (org-todo-keywords-1 (list "ADOPT")) )
    (should (equal (sbw/org-tech-radar-summaries->csv
                    (list (sbw/org-tech-radar-test--heading :state nil :heading "just-a-heading")
                          (sbw/org-tech-radar-test--heading :heading "kept"))
                    :render-markdown #'sbw/org-tech-radar-test--shout)
                   "\"kept\",\"ADOPT\",\"Engineering\",\"false\",\"<>\"\n"))))

(ert-deftest sbw/org-tech-radar-summaries->csv-given-unordered-headings-then-sorted-by-state-then-category-then-heading ()
  (let* ( (org-todo-keywords-1 (list "ADOPT" "TRIAL")) )
    (should (equal (sbw/org-tech-radar-summaries->csv
                    (list (sbw/org-tech-radar-test--heading :state "TRIAL" :heading "t")
                          (sbw/org-tech-radar-test--heading :heading "b")
                          (sbw/org-tech-radar-test--heading :heading "a"))
                    :render-markdown #'sbw/org-tech-radar-test--shout)
                   (concat "\"a\",\"ADOPT\",\"Engineering\",\"false\",\"<>\"\n"
                           "\"b\",\"ADOPT\",\"Engineering\",\"false\",\"<>\"\n"
                           "\"t\",\"TRIAL\",\"Engineering\",\"false\",\"<>\"\n")))))

(ert-deftest sbw/org-tech-radar-output-file-default-is-the-literal-path-the-radar-repo-has-always-used ()
  (should (equal (eval (car (get 'sbw/org-tech-radar-output-file 'standard-value)))
                 "~/Dev/my-stuff/tech-radar/tech-radar.csv")))

(ert-deftest sbw/org-tech-radar-source-file-default-is-the-org-file-in-the-dropbox-folder ()
  (should (equal (eval (car (get 'sbw/org-tech-radar-source-file 'standard-value)))
                 (sbw/dropbox-subfolder "org/current/work/tech-radar.org"))))

(ert-deftest sbw/org-tech-radar-generate-given-customised-files-then-reads-the-source-and-writes-the-output ()
  (let* ( (sbw/org-tech-radar-source-file "/in.org")
          (sbw/org-tech-radar-output-file "/out.csv")
          (writes nil) )
    (cl-letf ( ((symbol-function 'sbw/org-tech-radar-generate-tech-radar) (lambda (file) (concat "csv-of:" file)))
               ((symbol-function 'sbw/org-tech-radar--write-file)         (lambda (file content) (push (list file content) writes)))
               ((symbol-function 'message)                                #'ignore) )
      (sbw/org-tech-radar-generate))
    (should (equal writes (list (list "/out.csv" "csv-of:/in.org"))))))

(defun sbw/org-tech-radar-test--call-with-temp-dir (fn)
  (let* ( (dir (make-temp-file "tech-radar-test" t)) )
    (unwind-protect (funcall fn dir)
      (delete-directory dir t))))

(defun sbw/org-tech-radar-test--quietly (fn)
  (cl-letf ( ((symbol-function 'find-file) #'ignore)
             ((symbol-function 'message)   #'ignore) )
    (funcall fn)))

;; end to end

(ert-deftest sbw/org-tech-radar-generate-given-percent-in-heading-then-single-percent-in-the-csv-passed-on-to-be-written ()
  (sbw/org-tech-radar-test--call-with-temp-dir
   (lambda (dir)
     (let* ( (source (concat dir "/source.org")) )
       (f-write-text (concat "#+SEQ_TODO: ADOPT TRIAL\n* radar\n** Engineering\n:PROPERTIES:\n:CATEGORY: Engineering\n:END:\n*** ADOPT 100% done\n") 'utf-8 source)
       (should (equal (sbw/org-tech-radar-generate-tech-radar source)
                      "\"100% done\",\"ADOPT\",\"Engineering\",\"false\",\"\"\n"))))))

;; write-file

(ert-deftest sbw/org-tech-radar-write-file-given-content-then-file-is-header-row-then-content ()
  (sbw/org-tech-radar-test--call-with-temp-dir
   (lambda (dir)
     (let* ( (filename (concat dir "/radar.csv")) )
       (sbw/org-tech-radar-test--quietly
        (lambda () (sbw/org-tech-radar--write-file filename "a,b\n")))
       (should (equal (f-read-text filename 'utf-8)
                      "name,ring,quadrant,isNew,description\na,b\n"))))))

(ert-deftest sbw/org-tech-radar-write-file-given-one-missing-directory-level-then-creates-it ()
  (sbw/org-tech-radar-test--call-with-temp-dir
   (lambda (dir)
     (let* ( (filename (concat dir "/nested/radar.csv")) )
       (sbw/org-tech-radar-test--quietly
        (lambda () (sbw/org-tech-radar--write-file filename "x")))
       (should (f-exists? filename))))))

(ert-deftest sbw/org-tech-radar-write-file-given-two-missing-directory-levels-then-signals-file-missing-because-f-mkdir-makes-one-level ()
  (sbw/org-tech-radar-test--call-with-temp-dir
   (lambda (dir)
     (should-error (sbw/org-tech-radar-test--quietly
                    (lambda () (sbw/org-tech-radar--write-file (concat dir "/nested/deeper/radar.csv") "x")))
                   :type 'file-missing))))

;; commit

(defun sbw/org-tech-radar-test--git-calls (modified dir)
  (let* ( (calls nil) )
    (cl-letf ( ((symbol-function 'magit-anything-modified-p) (lambda (&rest _) modified))
               ((symbol-function 'magit-run-git)            (lambda (&rest args) (push (cons default-directory args) calls)))
               ((symbol-function 'message)                  #'ignore) )
      (let* ( (default-directory dir) )
        (sbw/org-tech-radar-commit)))
    (reverse calls)))

(ert-deftest sbw/org-tech-radar-commit-given-nothing-modified-then-runs-no-git-commands ()
  (should (null (sbw/org-tech-radar-test--git-calls nil "/tmp/somewhere/"))))

(ert-deftest sbw/org-tech-radar-commit-given-changes-then-commits-then-pushes-in-the-output-files-directory-whatever-the-current-one ()
  (let* ( (sbw/org-tech-radar-output-file "/tmp/radar-repo/radar.csv") )
    (should (equal (sbw/org-tech-radar-test--git-calls t "/tmp/somewhere-else/")
                   (list (list "/tmp/radar-repo/" "commit" "-am" "Update tech radar")
                         (list "/tmp/radar-repo/" "push"))))))

(ert-deftest sbw/org-tech-radar-commit-given-nothing-modified-then-asks-magit-in-the-output-files-directory ()
  (let* ( (sbw/org-tech-radar-output-file "/tmp/radar-repo/radar.csv")
          (asked-in nil) )
    (cl-letf ( ((symbol-function 'magit-anything-modified-p) (lambda (&rest _) (setq asked-in default-directory) nil))
               ((symbol-function 'message) #'ignore) )
      (let* ( (default-directory "/tmp/somewhere-else/") )
        (sbw/org-tech-radar-commit)))
    (should (equal asked-in "/tmp/radar-repo/"))))

(ert-deftest sbw/org-tech-radar-csv-document-given-content-then-header-row-then-content ()
  (should (equal (sbw/org-tech-radar--csv-document "a,b\n")
                 "name,ring,quadrant,isNew,description\na,b\n")))

(provide 'sbw-org-tech-radar-test)
