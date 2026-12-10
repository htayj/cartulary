(in-package #:cartulary.joshua)

;;; Logic variable helpers & standard CL [...] bracket reader syntax (zero external deps!)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun logic-variable-p (obj)
    "True when OBJ is a Joshua ?var logic variable symbol (e.g. ?ARMOR, ?X)."
    (and (symbolp obj)
         (not (null obj))
         (not (eq obj t))
         (not (keywordp obj))
         (let ((name (symbol-name obj)))
           (and (>= (length name) 2)
                (char= (char name 0) #\?)))))

  (defun anonymous-variable-p (obj)
    "True when OBJ is an anonymous wildcard logic variable (?_ or _)."
    (and (symbolp obj)
         (not (null obj))
         (not (eq obj t))
         (not (keywordp obj))
         (or (string= (symbol-name obj) "?_")
             (string= (symbol-name obj) "_"))))

  (defun logic-variable-name (sym)
    "Canonical lowercase ?name string for a Joshua logic variable symbol."
    (when (logic-variable-p sym)
      (string-downcase (symbol-name sym))))

  (defun unwrap-predication-form (form)
    "Recursively unwrap (predication-maker (quote X)) forms produced by [...] syntax."
    (cond ((and (consp form)
                (eq (first form) 'predication-maker)
                (= 2 (length form))
                (consp (second form))
                (eq (first (second form)) 'quote))
           (unwrap-predication-form (second (second form))))
          ((consp form)
           (mapcar #'unwrap-predication-form form))
          (t form)))

  (defun collect-logic-var-symbols (form)
    "Collect deduplicated non-anonymous ?var symbols appearing anywhere in FORM (in appearance order)."
    (let ((vars '()))
      (labels ((walk (x)
                 (cond ((and (logic-variable-p x) (not (anonymous-variable-p x)))
                        (pushnew x vars :test #'eq))
                       ((consp x)
                        (walk (car x))
                        (walk (cdr x))))))
        (walk (unwrap-predication-form form))
        (nreverse vars)))))

(defun read-joshua-predication (stream char)
  "Reader macro for [pred arg1 arg2 ...] producing (predication-maker '(pred arg1 arg2 ...))."
  (declare (ignore char))
  (let ((forms (read-delimited-list #\] stream t)))
    (list 'predication-maker (list 'quote forms))))

(defvar *saved-readtable* nil)

(defparameter *joshua-readtable*
  (let ((rt (copy-readtable nil)))
    (set-macro-character #\[ #'read-joshua-predication nil rt)
    (set-macro-character #\] (get-macro-character #\)) nil rt)
    rt)
  "Standard CL readtable extended with Joshua [...] predication bracket syntax.")

(defmacro enable-joshua-syntax ()
  "Enable Joshua [...] bracket syntax in the current readtable (scoped per file during compile/load)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (unless (eq *readtable* *joshua-readtable*)
       (setf *saved-readtable* *readtable*))
     (setf *readtable* *joshua-readtable*)))

(defmacro disable-joshua-syntax ()
  "Restore the readtable saved prior to ENABLE-JOSHUA-SYNTAX (or the standard readtable)."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf *readtable* (or *saved-readtable* (copy-readtable nil)))))

(defmacro with-joshua-syntax (() &body body)
  "Dynamically bind *READTABLE* to *JOSHUA-READTABLE* around BODY."
  `(let ((*readtable* *joshua-readtable*))
     ,@body))

(defun read-joshua-string (string &key (eof-error-p t) eof-value)
  "Read a Lisp form from STRING with Joshua [...] bracket syntax enabled."
  (with-joshua-syntax ()
    (read-from-string string eof-error-p eof-value)))
