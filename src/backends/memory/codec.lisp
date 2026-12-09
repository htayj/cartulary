(in-package #:cartulary.memory)

(defun copy-value (value)
  "Deep copy of any field value: strings, conses, JSON objects and arrays."
  (typecase value
    (string (copy-seq value))
    (cons (cons (copy-value (car value)) (copy-value (cdr value))))
    (hash-table (let ((copy (make-hash-table :test (hash-table-test value)
                                             :size (max 1 (hash-table-count value)))))
                  (maphash (lambda (key item) (setf (gethash key copy) (copy-value item))) value)
                  copy))
    (vector (map 'vector #'copy-value value))
    (t value)))

(defun copy-record (record)
  "Independent copy of RECORD: same class, deep-copied field values."
  (apply #'make-instance (class-of record)
         (loop for field in (record-spec-fields (record-spec-for record))
               for slot = (field-slot field)
               append (list (alexandria:make-keyword slot) (copy-value (slot-value record slot))))))

(defun record-cluster-id (record)
  "Owning cluster of RECORD, or NIL for records resolved through another record (justifications)."
  (typecase record
    (cluster (cluster-id record))
    (entity (entity-cluster-id record))
    (fact (fact-cluster-id record))
    (source-anchor (source-anchor-cluster-id record))
    (alignment (alignment-synth-cluster-id record))
    (synthesis-profile (synthesis-profile-synth-cluster-id record))
    (derivation (derivation-synth-cluster-id record))
    (event (event-cluster-id record))
    (schema-card (schema-card-cluster-id record))
    (predicate-def (predicate-def-cluster-id record))
    (cq-resolution (cq-resolution-cluster-id record))
    (rule (rule-cluster-id record))
    (t nil)))

(defun record-table-name (record)
  "The snapshot record class that stores RECORD."
  (or (car (find-if (lambda (entry) (typep record (car entry))) +snapshot-record-slots+))
      (error "~S has no snapshot table." record)))

(defun pack-vector-rows (rows)
  "ROWS: list of (qid vector); → row-major single-float matrix."
  (let ((matrix (make-array (* (length rows) +embedding-dimension+) :element-type 'single-float)))
    (loop for (nil vector) in rows
          for offset from 0 by +embedding-dimension+
          do (replace matrix vector :start1 offset))
    matrix))
