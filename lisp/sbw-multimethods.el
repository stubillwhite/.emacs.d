;;; sbw-multimethods.el --- Clojure-style multimethods  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(defvar *sbw/mm--registry*)

(defun sbw/mm--create-hash-table ()
  (make-hash-table :test 'equal)  )

(defun sbw/mm--set-registry (r)
  (setq *sbw/mm--registry* r))

(defun sbw/mm--get-registry ()
  (defvar *sbw/mm--registry* (sbw/mm--create-hash-table))
  *sbw/mm--registry*)

(defun sbw/mm--register-dispatch-handler (f-symbol dispatch-val handler-f)
  (-> (sbw/mm--get-registry)
    (sbw/ht-assoc-in (list f-symbol dispatch-val) handler-f)
    (sbw/mm--set-registry))
  f-symbol)

(defun sbw/mm--register-multimethod (f)
  (-> (sbw/mm--get-registry)
    (sbw/ht-assoc f (sbw/mm--create-hash-table))
    (sbw/mm--set-registry)))

(defun sbw/mm--unregister-multimethod (f)
  (-> (sbw/mm--get-registry)
    (sbw/ht-dissoc f)
    (sbw/mm--set-registry)))

(defun sbw/mm--get-handler (f-symbol dispatch-func args)
  (let* ( (dispatch-val (apply dispatch-func args))
          (handler      (sbw/ht-get-in (sbw/mm--get-registry) (list f-symbol (vector dispatch-val)))))
    (if handler
      handler
      (signal 'wrong-type-argument dispatch-val))))

(defmacro sbw/mm--create-multimethod-function (f-symbol dispatch-func)
  `(defun ,f-symbol (&rest args)
     (let* ( (handler-f (sbw/mm--get-handler (quote ,f-symbol) ,dispatch-func args)) )
       (apply handler-f args))))

(defmacro sbw/mm-defmulti (name dispatch-func)
  "Define NAME as a multimethod dispatched by DISPATCH-FUNC."
  (let ( (f-symbol (intern (symbol-name name))) )
    `(progn
       (sbw/mm--register-multimethod (quote ,f-symbol))
       (sbw/mm--create-multimethod-function ,f-symbol ,dispatch-func))))

(defmacro sbw/mm-defmethod (name dispatch-val sig body)
  "Define the method of multimethod NAME for DISPATCH-VAL.
SIG is the parameter signature and BODY the method body."
  (let ( (f-symbol (intern (symbol-name name))) )
      `(sbw/mm--register-dispatch-handler (quote ,f-symbol) ,dispatch-val (lambda ,sig ,body))))

(defmacro sbw/mm-undefmulti (name)
  "Undefine NAME as a multimethod."
  (let ( (f-symbol (intern (symbol-name name))) )
    `(progn
       (sbw/mm--unregister-multimethod (quote ,f-symbol)))))

(provide 'sbw-multimethods)
;;; sbw-multimethods.el ends here
