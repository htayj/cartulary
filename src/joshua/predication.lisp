(in-package #:cartulary.joshua)

;;; Conditions, Truth Values, Predications, and Derivation Objects

(define-condition joshua-error (error)
  ((message :initarg :message :initform nil :reader joshua-error-message))
  (:report (lambda (c stream)
             (format stream "~A~@[: ~A~]" (type-of c) (joshua-error-message c)))))

(define-condition no-current-joshua-kb (joshua-error) ()
  (:default-initargs :message "No current Cartulary KB/cluster is bound for Joshua (use WITH-JOSHUA-KB)."))

(define-condition variables-not-allowed-error (joshua-error)
  ((predication :initarg :predication :initform nil :reader variables-not-allowed-predication)))

(define-condition unsupported-operation-error (joshua-error)
  ((operation :initarg :operation :initform nil :reader unsupported-operation-name)
   (predicate :initarg :predicate :initform nil :reader unsupported-operation-predicate)))

(define-condition joshua-contradiction (joshua-error)
  ((predication :initarg :predication :initform nil :reader contradiction-predication)
   (culprits :initarg :culprits :initform nil :reader contradiction-culprits)))

;;; 4-valued Joshua truth lattice (aligned with cartulary.ltms)

(defparameter *true* :true)
(defparameter *false* :false)
(defparameter *unknown* :unknown)
(defparameter *contradictory* :contradictory)

;;; Predication class

(defclass predication ()
  ((statement :initarg :statement :reader predication-statement)
   (truth-value :initarg :truth-value :initform *unknown* :accessor %predication-truth-value)
   (fact-id :initarg :fact-id :initform nil :accessor predication-fact-id)
   (cluster-id :initarg :cluster-id :initform nil :accessor predication-cluster-id)
   (in-database-p :initarg :in-database-p :initform nil :accessor predication-in-database-p)
   (has-variables-p :initarg :has-variables-p :initform nil :reader predication-has-variables-p)
   (canonical-p :initarg :canonical-p :initform nil :accessor predication-canonical-p)))

(defmethod print-object ((p predication) stream)
  (print-unreadable-object (p stream :type t :identity nil)
    (format stream "[~{~S~^ ~}] (~(~A~))"
            (predication-statement p)
            (%predication-truth-value p))))

(defun predicationp (obj)
  (typep obj 'predication))

(defun predication-predicate (pred)
  (first (predication-statement pred)))

(defun predication-args (pred)
  (rest (predication-statement pred)))

(defun statement-has-variables-p (stmt)
  (labels ((walk (x)
             (cond ((or (logic-variable-p x) (anonymous-variable-p x)) t)
                   ((consp x) (or (walk (car x)) (walk (cdr x))))
                   (t nil))))
    (walk stmt)))

(defun normalize-statement (stmt)
  "Unwrap any nested predication objects or (predication-maker (quote ...)) forms."
  (cond ((predicationp stmt) (predication-statement stmt))
        ((and (consp stmt)
              (eq (first stmt) 'predication-maker)
              (= 2 (length stmt))
              (consp (second stmt))
              (eq (first (second stmt)) 'quote))
         (normalize-statement (second (second stmt))))
        ((consp stmt)
         (mapcar #'normalize-statement stmt))
        (t stmt)))

(defun predication-maker (statement)
  "Construct a Joshua PREDICATION from STATEMENT (a list '(pred arg1 arg2 ...))."
  (if (predicationp statement)
      statement
      (let ((norm (normalize-statement statement)))
        (unless (and (consp norm) (symbolp (first norm)))
          (error 'joshua-error :message (format nil "Invalid predication statement ~S." statement)))
        (make-instance 'predication
                       :statement norm
                       :truth-value *unknown*
                       :has-variables-p (statement-has-variables-p norm)))))

;;; Derivation / proof object delivered to ASK continuations

(defstruct (derivation (:copier nil))
  (query nil)
  (truth-value *true*)
  (database-predication nil)
  (bindings '() :type list) ; alist of (var-name-string . lisp-value)
  (proof nil)
  (rule-name nil)
  (source :data :type keyword))

(defun ask-database-predication (derivation)
  (and (derivation-p derivation) (derivation-database-predication derivation)))

(defun ask-query (derivation)
  (and (derivation-p derivation) (derivation-query derivation)))

(defun ask-truth-value (derivation)
  (and (derivation-p derivation) (derivation-truth-value derivation)))

(defun ask-bindings (derivation)
  (and (derivation-p derivation) (derivation-bindings derivation)))

(defun ask-proof (derivation)
  (and (derivation-p derivation) (derivation-proof derivation)))

(defun ask-source (derivation)
  (and (derivation-p derivation) (derivation-source derivation)))

(defun derivation-binding (derivation var)
  "Look up VAR (symbol like ?ARMOR or string \"?armor\") in DERIVATION's bindings."
  (let* ((vname (if (stringp var) (string-downcase var) (logic-variable-name var)))
         (cell (assoc vname (derivation-bindings derivation) :test #'string=)))
    (if cell
        (values (cdr cell) t)
        (values nil nil))))
