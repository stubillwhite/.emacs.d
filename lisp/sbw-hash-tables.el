;;; sbw-hash-tables.el --- Hash-table helpers modelled on the Clojure API  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

;; Functions for hash-table manipulation, heavily stolen from Clojure's API

;; TODO: This should be replaced by ht

(require 'dash)
(require 'subr-x)
(require 'sbw-value-eq)

(defun sbw/ht-create--internal (comp keyvals)
  (let* ( (even? (lambda (x) (= 0 (mod x 2)))) )
    (when (not (funcall even? (length keyvals)))
      (signal 'wrong-number-of-arguments keyvals))
    (-reduce-from
      (lambda (acc kv) (puthash (car kv) (cadr kv) acc) acc)
      (make-hash-table :test comp)
      (-partition 2 keyvals))))

(defun sbw/ht-create-with-comparator (comp &rest keyvals)
  "Return a new hash-table with comparator COMP.
The initial content is specified by the KEYVALS key and value sequence."
  (sbw/ht-create--internal comp keyvals))

(defun sbw/ht-create (&rest keyvals)
  "Return a new hash-table with an equal comparator.
The initial content is specified by the KEYVALS key and value sequence."
  (sbw/ht-create--internal 'sbw/value-eq-test keyvals))

(defun sbw/ht-keys (hash-table)
  "Return the keys from HASH-TABLE."
  (hash-table-keys hash-table))

(defun sbw/ht-vals (hash-table)
  "Return the values from HASH-TABLE."
  (hash-table-values hash-table))

(defun sbw/ht-get (hash-table k &optional default)
  "Return the value associated with key K in HASH-TABLE.
Return nil or DEFAULT if no such key exists."
  (gethash k hash-table default))

(defun sbw/ht-get-in (hash-table ks &optional default)
  "Return the value in HASH-TABLE at the path specified by KS.
KS is a sequence of keys into the structure.
DEFAULT is the value used for a missing key."
  (seq-reduce
    (lambda (acc x)
      (cond
        ((hash-table-p acc) (sbw/ht-get acc x default))
        (t                  (signal 'wrong-type-argument acc))))
    ks
    hash-table))

(defun sbw/ht-contains? (hash-table k)
  "Return t if K is a key in HASH-TABLE, nil otherwise."
  (and (-contains? (sbw/ht-keys hash-table) k) t))

(defun sbw/ht-copy (hash-table)
  "Return a copy of HASH-TABLE."
  (copy-hash-table hash-table))

(defun sbw/ht-merge (&rest hash-tables)
  "Return a new hash-table with all of HASH-TABLES merged together.
If a key occurs in more than one of HASH-TABLES then the
latter (left-to-right) will be the mapping in the result."
  (-reduce-from
    (lambda (acc ht) (maphash (lambda (k v) (puthash k v acc)) ht) acc)
    (sbw/ht-create)
    hash-tables))

(defun sbw/ht-assoc (hash-table k v)
  "Return a copy of HASH-TABLE with K mapped to V."
  (sbw/ht-merge hash-table (sbw/ht-create k v)))

(defun sbw/ht-dissoc (hash-table k)
  "Return a copy of HASH-TABLE with K removed."
  (let* ( (copy (sbw/ht-copy hash-table)) )
    (remhash k copy)
    copy))

(defun sbw/ht-select-keys (hash-table ks)
  "Return a copy of HASH-TABLE with only the keys in KS.
The values are those associated with the specified keys."
  (-reduce-from
    (lambda (acc k)
      (let* ( (v (gethash k hash-table :sbw/key-not-found)) )
        (when (not (equal v :sbw/key-not-found))
          (puthash k (gethash k hash-table) acc))
        acc))
    (sbw/ht-create)
    (append ks nil)))

(defun sbw/ht-zipmap (ks vals)
  "Return a new HASH-TABLE with keys KS mapped to VALS."
  (-reduce-from
    (lambda (acc v) (sbw/ht-assoc acc (car v) (cadr v)))
    (sbw/ht-create)
    (-partition 2 (-interleave ks vals))))

(defun sbw/ht-map-vals (f hash-table)
  "Return a copy of HASH-TABLE with F applied to each value."
  (-let* ( (keys (sbw/ht-keys hash-table)) )
    (apply 'sbw/ht-create (-interleave keys (-map (lambda (x) (funcall f (sbw/ht-get hash-table x))) keys)))))

(defun sbw/ht-update (hash-table k f)
  "Return a copy of HASH-TABLE with the value for key K updated.
F is a function that will take the old value and return the new value."
  (let* ( (v (funcall f (sbw/ht-get hash-table k))) )
    (sbw/ht-merge hash-table (sbw/ht-create k v))))

(defun sbw/ht-update-in (hash-table ks f)
  "Return HASH-TABLE with the value at the path KS updated by F.
KS is a sequence of keys to the structure, and F is a function that
will take the old value and return the new value. If any levels do
not exist then new tables will be created."
  (let* ( (k-seq (seq-into ks 'list))
          (k     (car k-seq))
          (ks    (cdr k-seq)) )
    (if (seq-empty-p ks)
      (sbw/ht-assoc hash-table k (funcall f (sbw/ht-get hash-table k)))
      (sbw/ht-assoc hash-table k (sbw/ht-update-in (sbw/ht-get hash-table k (sbw/ht-create)) ks f)))))

(defun sbw/ht-assoc-in (hash-table ks v)
  "Return HASH-TABLE with the value V associated at the path KS.
KS is a sequence of keys to the structure. If any levels do not
exist then new tables will be created."
  (sbw/ht-update-in hash-table ks (lambda (_x) v)))


(provide 'sbw-hash-tables)
;;; sbw-hash-tables.el ends here
