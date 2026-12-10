(in-package #:cartulary.gateway)

;;; JSON Schema 2020-12 DSL helpers.
;;; Schemas are jzon-shaped values (see CARTULARY.CORE:JSON-OBJECT); NIL means JSON false.
;;; Every object schema with "properties" sets additionalProperties:false; map-shaped
;;; objects constrain propertyNames and additionalProperties instead.

(alexandria:define-constant +json-schema-dialect+
    "https://json-schema.org/draft/2020-12/schema" :test #'string=)

(defun s-string (&key pattern min-length format)
  (let ((schema (json-object "type" "string")))
    (when pattern (setf (gethash "pattern" schema) pattern))
    (when min-length (setf (gethash "minLength" schema) min-length))
    (when format (setf (gethash "format" schema) format))
    schema))

(defun s-numeric (type minimum maximum default default-p)
  (let ((schema (json-object "type" type)))
    (when minimum (setf (gethash "minimum" schema) minimum))
    (when maximum (setf (gethash "maximum" schema) maximum))
    (when default-p (setf (gethash "default" schema) default))
    schema))

(defun s-integer (&key minimum maximum (default nil default-p))
  (s-numeric "integer" minimum maximum default default-p))

(defun s-number (&key minimum maximum (default nil default-p))
  (s-numeric "number" minimum maximum default default-p))

(defun s-count () (s-integer :minimum 0))

(defun s-boolean (&key (default nil default-p))
  (let ((schema (json-object "type" "boolean")))
    (when default-p (setf (gethash "default" schema) default))
    schema))

(defun s-array (items &key min-items max-items)
  (let ((schema (json-object "type" "array" "items" items)))
    (when min-items (setf (gethash "minItems" schema) min-items))
    (when max-items (setf (gethash "maxItems" schema) max-items))
    schema))

(defun s-pair (first second)
  (json-object "type" "array" "prefixItems" (vector first second)
               "items" nil "minItems" 2 "maxItems" 2))

(defun s-any () (json-object))

(defun s-nullable (schema)
  (json-object "anyOf" (vector schema (json-object "type" "null"))))

(defun s-enum (strings &key (default nil default-p))
  (let ((schema (json-object "type" "string" "enum" (coerce strings 'vector))))
    (when default-p (setf (gethash "default" schema) default))
    schema))

(defun s-vocab (vocabulary &key only (default nil default-p))
  (let ((strings (if only (mapcar #'vocab-string only) (vocabulary-strings vocabulary))))
    (if default-p (s-enum strings :default default) (s-enum strings))))

(defun req (name schema) (list name schema t))
(defun opt (name schema) (list name schema nil))

(defun s-object (&rest properties)
  (let ((props (json-object))
        (required '()))
    (loop for (name schema required-p) in properties
          do (setf (gethash name props) schema)
             (when required-p (push name required)))
    (let ((schema (json-object "type" "object" "properties" props "additionalProperties" nil)))
      (when required
        (setf (gethash "required" schema) (coerce (nreverse required) 'vector)))
      schema)))

(defun s-map (value-schema &key key-schema)
  (let ((schema (json-object "type" "object" "additionalProperties" value-schema)))
    (when key-schema (setf (gethash "propertyNames" schema) key-schema))
    schema))

(defun s-free-object ()
  (json-object "type" "object" "additionalProperties" t))

(defun with-keys (schema &rest keys-and-values)
  (let ((copy (alexandria:copy-hash-table schema)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key copy) value))
    copy))
