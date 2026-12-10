(in-package #:cartulary.core)

(define-condition cartulary-error (error)
  ((message :initarg :message :initform nil :reader error-message))
  (:report (lambda (condition stream)
             (format stream "~A~@[: ~A~]"
                     (condition-wire-name condition) (error-message condition)))))

(defgeneric condition-json-rpc-code (condition)
  (:documentation "JSON-RPC error.code; MCP tool calls carry it inside isError results."))

(defgeneric condition-rest-status (condition)
  (:documentation "HTTP status for the REST transport."))

(defgeneric condition-data (condition)
  (:documentation "Plist of the condition's contract slots, superclass slots first.")
  (:method-combination append :most-specific-last))

(defmethod condition-data append ((condition cartulary-error))
  '())

(defun condition-wire-name (condition)
  (string-downcase (symbol-name (type-of condition))))

(defmacro define-cartulary-error (name (&rest parents) (&rest slots) &key code status default-initargs)
  `(progn
     (define-condition ,name ,parents
       ,(loop for slot in slots
              collect `(,slot :initarg ,(alexandria:make-keyword slot)
                              :initform nil
                              :reader ,(alexandria:symbolicate name '#:- slot)))
       ,@(when default-initargs `((:default-initargs ,@default-initargs))))
     ,@(when code
         `((defmethod condition-json-rpc-code ((condition ,name)) ,code)))
     ,@(when status
         `((defmethod condition-rest-status ((condition ,name)) ,status)))
     ,@(when slots
         `((defmethod condition-data append ((condition ,name))
             (list ,@(loop for slot in slots
                           collect (alexandria:make-keyword slot)
                           collect `(slot-value condition ',slot))))))
     ',name))

(define-cartulary-error validation-error (cartulary-error) (field)
  :code -32602 :status 400)

(define-cartulary-error duplicate-entity (validation-error) (existing-qid))

(define-cartulary-error not-found (cartulary-error) (kind id)
  :code -32004 :status 404)

(define-cartulary-error cluster-not-found (not-found) ()
  :default-initargs (:kind "cluster"))

(define-cartulary-error entity-not-found (not-found) ()
  :default-initargs (:kind "entity"))

(define-cartulary-error fact-not-found (not-found) ()
  :default-initargs (:kind "fact"))

(define-cartulary-error layer-boundary-violation (cartulary-error) (cluster-id rule offending reason)
  :code -32010 :status 422)

(define-cartulary-error missing-source-anchor (layer-boundary-violation) ()
  :default-initargs (:rule "missing-source-anchor"))

(define-cartulary-error forbidden-predicate (layer-boundary-violation) ()
  :default-initargs (:rule "forbidden-predicate"))

(define-cartulary-error cross-layer-reference (layer-boundary-violation) ()
  :default-initargs (:rule "cross-layer-reference"))

(define-cartulary-error phantom-import (layer-boundary-violation) ()
  :default-initargs (:rule "phantom-import"))

(define-cartulary-error freehand-target-noun (layer-boundary-violation) ()
  :default-initargs (:rule "freehand-target-noun"))

(define-cartulary-error untraceable-design-entity (layer-boundary-violation) ()
  :default-initargs (:rule "untraceable-design-entity"))

(define-cartulary-error single-valued-conflict (cartulary-error) (predicate subject existing-fact-ids)
  :code -32011 :status 409)

(define-cartulary-error gate-not-ready (cartulary-error) (cluster-id counters)
  :code -32012 :status 409)

(define-cartulary-error stale-cluster-version (cartulary-error) (expected actual)
  :code -32013 :status 409)

(define-cartulary-error revision-immutable (cartulary-error) (cluster-id superseded-by)
  :code -32014 :status 409)

(define-cartulary-error uniqueness-violation (cartulary-error)
  (predicate subject existing-subject existing-fact-ids)
  :code -32015 :status 409)

(define-cartulary-error entity-referenced (cartulary-error)
  (qid referencing-fact-ids)
  :code -32016 :status 409)

(define-cartulary-error backend-error (cartulary-error) (backend cause)
  :code -32603 :status 503)

(defun invalid (field control &rest arguments)
  "Signal VALIDATION-ERROR about wire FIELD."
  (error 'validation-error :field field :message (apply #'format nil control arguments)))
