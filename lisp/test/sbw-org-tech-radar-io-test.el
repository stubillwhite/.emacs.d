;; -*- lexical-binding: t; -*-
(require 'sbw-org-tech-radar-io)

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


(provide 'sbw-org-tech-radar-io-test)
