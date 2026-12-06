(in-package #:cartulary.core)

;;; JSON values use jzon's native shapes: EQUAL hash-tables with string keys for objects,
;;; vectors (or lists) for arrays, T / NIL for true / false, and the symbol NULL for null.

(defun json-object (&rest keys-and-values)
  (let ((object (make-hash-table :test 'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key object) value))
    object))

(defun parse-json (string)
  (jzon:parse string))

(defun json-null-p (value) (eq value 'null))

(defun write-json (value stream)
  "Canonical compact JSON: object keys sorted, no whitespace."
  (typecase value
    (hash-table
     (write-char #\{ stream)
     (loop for (key . more) on (sort (alexandria:hash-table-keys value) #'string<)
           do (write-string (jzon:stringify key) stream)
              (write-char #\: stream)
              (write-json (gethash key value) stream)
              (when more (write-char #\, stream)))
     (write-char #\} stream))
    ((or (and vector (not string)) cons)
     (write-char #\[ stream)
     (let ((first t))
       (map nil (lambda (item)
                  (unless first (write-char #\, stream))
                  (setf first nil)
                  (write-json item stream))
            value))
     (write-char #\] stream))
    (t (write-string (jzon:stringify value) stream))))

(defun json-string (value)
  (with-output-to-string (out) (write-json value out)))

(defun snake->kebab (name)
  (substitute #\- #\_ (string-downcase name)))

;;; Record fields ⇄ JSON

(defun encode-object-ref (object)
  (if (entity-object-p object)
      (json-object "entity" (object-qid object))
      (let ((encoded (json-object "literal" (object-literal-value object))))
        (alexandria:when-let ((datatype (object-literal-datatype object)))
          (setf (gethash "datatype" encoded) (vocab-string datatype)))
        encoded)))

(defun decode-object-ref (json field)
  (unless (hash-table-p json)
    (invalid field "~S is not an object ref." json))
  (let ((keys (sort (alexandria:hash-table-keys json) #'string<)))
    (cond ((equal keys '("entity"))
           (make-entity-object (gethash "entity" json)))
          ((or (equal keys '("literal")) (equal keys '("datatype" "literal")))
           (make-literal-object (gethash "literal" json)
                                (alexandria:when-let ((datatype (gethash "datatype" json)))
                                  (parse-vocab 'literal-datatype datatype :field field))))
          (t (invalid field "~S is neither {entity} nor {literal, datatype?}." keys)))))

(defun encode-scalar (kind value)
  (cond ((consp kind) (vocab-string value))
        ((eq kind :object-ref) (encode-object-ref value))
        ((eq kind :boolean) (if value t nil))
        (t value)))

(defun encode-field-value (kind value)
  (cond ((list-kind-p kind)
         (map 'vector (lambda (item) (encode-scalar (second kind) item)) value))
        ((eq kind :weights)
         (let ((object (json-object)))
           (loop for (cluster-id . weight) in value
                 do (setf (gethash cluster-id object) (or weight 'null)))
           object))
        ((eq kind :boolean) (if value t nil))
        ((null value) 'null)
        (t (encode-scalar kind value))))

(defun decode-scalar (kind json field)
  (cond ((consp kind) (parse-vocab (second kind) json :field field))
        ((eq kind :object-ref) (decode-object-ref json field))
        ((eq kind :number) (if (realp json) json (invalid field "~S is not a number." json)))
        (t json)))

(defun decode-field-value (kind json field)
  (cond ((list-kind-p kind)
         (unless (or (vectorp json) (listp json))
           (invalid field "~S is not an array." json))
         (map 'list (lambda (item) (decode-scalar (second kind) item field)) json))
        ((eq kind :weights)
         (unless (hash-table-p json)
           (invalid field "~S is not a weights object." json))
         (sort (loop for cluster-id being the hash-keys of json using (hash-value weight)
                     collect (cons cluster-id (if (json-null-p weight) nil weight)))
               #'string< :key #'car))
        ((eq kind :boolean) (and json t))
        ((json-null-p json) nil)
        (t (decode-scalar kind json field))))

(defun record->json (record)
  (let ((object (json-object)))
    (dolist (field (record-spec-fields (record-spec-for record)) object)
      (setf (gethash (field-wire-key field) object)
            (encode-field-value (field-kind field) (slot-value record (field-slot field)))))))

(defun json->record-initargs (spec json &key ignore-keys)
  "Strictly decode JSON into initargs for SPEC's class; unknown keys are rejected."
  (unless (hash-table-p json)
    (invalid (record-spec-wire-name spec) "~S is not a JSON object." json))
  (let ((known (append ignore-keys (mapcar #'field-wire-key (record-spec-fields spec)))))
    (alexandria:maphash-keys
     (lambda (key)
       (unless (member key known :test #'string=)
         (invalid key "~A has no field ~S." (record-spec-wire-name spec) key)))
     json))
  (loop for field in (record-spec-fields spec)
        for key = (field-wire-key field)
        for (json-value present) = (multiple-value-list (gethash key json))
        when present
          append (list (alexandria:make-keyword (field-slot field))
                       (decode-field-value (field-kind field) json-value key))))

(defun cluster->json (cluster)
  (let ((object (record->json cluster)))
    (setf (gethash "layer_kind" object) (vocab-string (cluster-layer-kind cluster)))
    object))

(defun json->cluster (json)
  (let ((spec (record-spec-named 'cluster)))
    (apply #'make-cluster-instance
           :layer-kind (parse-vocab 'layer-kind (gethash "layer_kind" json) :field "layer_kind")
           (json->record-initargs spec json :ignore-keys '("layer_kind")))))

(defun json->record (class-name json)
  (if (eq class-name 'cluster)
      (json->cluster json)
      (apply #'make-instance class-name
             (json->record-initargs (record-spec-named class-name) json))))

;;; wire-form

(defmethod wire-form ((object t))
  (if (or (stringp object) (realp object) (hash-table-p object))
      object
      (princ-to-string object)))

(defmethod wire-form ((object symbol))
  (case object
    ((t) t)
    ((nil) (vector))
    (:null 'null)
    (:false nil)
    (t (if (keywordp object) (vocab-string object) (string-downcase (symbol-name object))))))

(defmethod wire-form ((object cons))
  (map 'vector #'wire-form object))

(defmethod wire-form ((object vector))
  (if (stringp object) object (map 'vector #'wire-form object)))

(defmethod wire-form ((object record))
  (record->json object))

(defmethod wire-form ((object cluster))
  (cluster->json object))

(defun result->json (plist)
  "Result plist → JSON object; :fact-ids becomes \"fact_ids\", values go through WIRE-FORM."
  (let ((object (json-object)))
    (loop for (key value) on plist by #'cddr
          do (setf (gethash (kebab->snake key) object) (wire-form value)))
    object))

(defmethod wire-form ((condition cartulary-error))
  (json-object "code" (condition-json-rpc-code condition)
               "condition" (condition-wire-name condition)
               "message" (princ-to-string condition)
               "data" (let ((data (json-object)))
                        (loop for (key value) on (condition-data condition) by #'cddr
                              do (setf (gethash (kebab->snake key) data)
                                       (if (null value) 'null (wire-form value))))
                        data)))
