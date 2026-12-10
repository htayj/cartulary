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

(defvar *json-escape-non-ascii* nil
  "When true, WRITE-JSON-STRING escapes all characters with code >= #x80 as \\uXXXX.")

(defun json-char-needs-escape-p (c)
  (let ((code (char-code c)))
    (or (< code #x20) (= code #x22) (= code #x5C)
        (and *json-escape-non-ascii* (> code #x7E)))))

(defun write-json-unicode-escape (code stream)
  (if (<= code #xFFFF)
      (format stream "\\u~4,'0X" code)
      (let* ((adjusted (- code #x10000))
             (high (+ #xD800 (ash adjusted -10)))
             (low (+ #xDC00 (logand adjusted #x3FF))))
        (format stream "\\u~4,'0X\\u~4,'0X" high low))))

(defun write-json-string (string stream)
  (write-char #\" stream)
  (if (notany #'json-char-needs-escape-p string)
      (write-string string stream)
      (loop for c across string
            for code = (char-code c)
            do (case c
                 (#\" (write-string "\\\"" stream))
                 (#\\ (write-string "\\\\" stream))
                 (#\Backspace (write-string "\\b" stream))
                 (#\Page (write-string "\\f" stream))
                 (#\Newline (write-string "\\n" stream))
                 (#\Return (write-string "\\r" stream))
                 (#\Tab (write-string "\\t" stream))
                 (otherwise
                  (if (or (< code #x20) (and *json-escape-non-ascii* (> code #x7E)))
                      (write-json-unicode-escape code stream)
                      (write-char c stream))))))
  (write-char #\" stream))

(defun write-object-ref-json (object stream)
  (cond ((entity-object-p object)
         (write-string "{\"entity\":" stream)
         (write-json-string (object-qid object) stream)
         (write-char #\} stream))
        ((absent-object-p object)
         (write-string "{\"absent\":true}" stream))
        (t
         (let ((datatype (object-literal-datatype object)))
           (write-char #\{ stream)
           (when datatype
             (write-string "\"datatype\":" stream)
             (write-json-string (vocab-string datatype) stream)
             (write-char #\, stream))
           (write-string "\"literal\":" stream)
           (write-json (object-literal-value object) stream)
           (write-char #\} stream)))))

(defun write-scalar-json (kind value stream)
  (cond ((consp kind) (write-json-string (vocab-string value) stream))
        ((eq kind :object-ref) (write-object-ref-json value stream))
        ((eq kind :boolean) (write-string (if value "true" "false") stream))
        (t (write-json value stream))))

(defun write-field-value-json (kind value stream)
  (cond ((list-kind-p kind)
         (write-char #\[ stream)
         (let ((elem-kind (second kind))
               (first t))
           (dolist (item value)
             (unless first (write-char #\, stream))
             (setf first nil)
             (write-scalar-json elem-kind item stream)))
         (write-char #\] stream))
        ((eq kind :weights)
         (write-char #\{ stream)
         (let ((pairs (sort (copy-list value) #'string< :key #'car))
               (first t))
           (loop for (cluster-id . weight) in pairs
                 do (unless first (write-char #\, stream))
                    (setf first nil)
                    (write-json-string cluster-id stream)
                    (write-char #\: stream)
                    (if weight
                        (write-json weight stream)
                        (write-string "null" stream))))
         (write-char #\} stream))
        ((eq kind :boolean) (write-string (if value "true" "false") stream))
        ((null value) (write-string "null" stream))
        (t (write-scalar-json kind value stream))))

(defun write-record-json (record stream &key include-record-type)
  "Write RECORD as canonical compact JSON directly to STREAM without building a hash table."
  (let* ((spec (record-spec-for record))
         (fields (record-spec-sorted-fields spec))
         (wrote-layer (not (typep record 'cluster)))
         (wrote-record (not include-record-type))
         (first t))
    (flet ((emit-key (key)
             (unless first (write-char #\, stream))
             (setf first nil)
             (write-json-string key stream)
             (write-char #\: stream)))
      (write-char #\{ stream)
      (dolist (field fields)
        (let ((key (field-wire-key field)))
          (when (and (not wrote-layer) (string< "layer_kind" key))
            (setf wrote-layer t)
            (emit-key "layer_kind")
            (write-json-string (vocab-string (cluster-layer-kind record)) stream))
          (when (and (not wrote-record) (string< "record" key))
            (setf wrote-record t)
            (emit-key "record")
            (write-json-string (record-spec-wire-name spec) stream))
          (emit-key key)
          (write-field-value-json (field-kind field)
                                  (slot-value record (field-slot field))
                                  stream)))
      (unless wrote-layer
        (emit-key "layer_kind")
        (write-json-string (vocab-string (cluster-layer-kind record)) stream))
      (unless wrote-record
        (emit-key "record")
        (write-json-string (record-spec-wire-name spec) stream))
      (write-char #\} stream))))

(defun write-json (value stream)
  "Canonical compact JSON: object keys sorted, no whitespace."
  (typecase value
    (string (write-json-string value stream))
    (integer (princ value stream))
    (symbol
     (cond ((eq value t) (write-string "true" stream))
           ((null value) (write-string "false" stream))
           ((eq value 'null) (write-string "null" stream))
           (t (jzon:stringify value :stream stream))))
    (record
     (write-record-json value stream))
    (hash-table
     (write-char #\{ stream)
     (loop for (key . more) on (sort (alexandria:hash-table-keys value) #'string<)
           do (write-json-string key stream)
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
    (t (jzon:stringify value :stream stream))))

(defun json-string (value)
  (with-output-to-string (out) (write-json value out)))

(defun snake->kebab (name)
  (substitute #\- #\_ (string-downcase name)))

;;; Record fields ⇄ JSON

(defun encode-object-ref (object)
  (cond ((entity-object-p object)
         (json-object "entity" (object-qid object)))
        ((absent-object-p object)
         (json-object "absent" t))
        (t
         (let ((encoded (json-object "literal" (object-literal-value object))))
           (alexandria:when-let ((datatype (object-literal-datatype object)))
             (setf (gethash "datatype" encoded) (vocab-string datatype)))
           encoded))))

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
          ((equal keys '("absent"))
           (unless (eq (gethash "absent" json) t)
             (invalid field "absent object ref requires absent to be true, not ~S." (gethash "absent" json)))
           (make-absent-object))
          (t (invalid field "~S is neither {entity}, {literal, datatype?}, nor {absent: true}." keys)))))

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
  (let* ((fields (record-spec-fields (record-spec-for record)))
         (object (make-hash-table :test 'equal :size (length fields))))
    (dolist (field fields object)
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
    (unless (hash-table-p json)
      (invalid (record-spec-wire-name spec) "~S is not a JSON object." json))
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
