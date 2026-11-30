;; -*- lexical-binding: t; -*-
(require 'sbw-org-tech-radar)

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

(ert-deftest sbw/org-tech-radar-summary-comparator-given-state-not-in-todo-keywords-then-sorts-after-every-known-state ()
  (let* ( (org-todo-keywords-1 (list "ADOPT")) )
    (should (sbw/org-tech-radar--summary-comparator
             (sbw/org-tech-radar-test--summary "ADOPT" "Z" "z")
             (sbw/org-tech-radar-test--summary "BOGUS" "A" "a")))
    (should-not (sbw/org-tech-radar--summary-comparator
                 (sbw/org-tech-radar-test--summary "BOGUS" "A" "a")
                 (sbw/org-tech-radar-test--summary "ADOPT" "Z" "z")))))

(ert-deftest sbw/org-tech-radar-summary-comparator-given-two-unknown-states-then-orders-by-category-then-heading ()
  (let* ( (org-todo-keywords-1 (list "ADOPT")) )
    (should (sbw/org-tech-radar--summary-comparator
             (sbw/org-tech-radar-test--summary "BOGUS" "A" "a")
             (sbw/org-tech-radar-test--summary "OTHER" "A" "b")))))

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

(ert-deftest sbw/org-tech-radar-csv-document-given-content-then-header-row-then-content ()
  (should (equal (sbw/org-tech-radar--csv-document "a,b\n")
                 "name,ring,quadrant,isNew,description\na,b\n")))


(provide 'sbw-org-tech-radar-test)
