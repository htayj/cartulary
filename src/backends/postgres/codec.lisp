(in-package #:cartulary.postgres)

;;; SQL identifiers come exclusively from this mapping and core's declared
;;; fields. Bind the row as JSON so Postgres handles arrays, quoting and casts.
(defun record-table (class)
  (ecase class
    (cluster "clusters")
    (entity "entities")
    (fact "facts")
    (justification "justifications")
    (schema-card "schema_cards")
    (predicate-def "predicates")
    (source-anchor "source_anchors")
    (competency-question "competency_questions")
    (cq-resolution "cq_resolutions")
    (alignment "alignments")
    (synthesis-profile "synthesis_profiles")
    (derivation "derivations")
    (event "review_events")))

(defun owner-column (class)
  (case class
    (cluster "id")
    ((alignment synthesis-profile derivation) "synth_cluster_id")
    (t "cluster_id")))

(defun field-column (field)
  (case (field-kind field)
    (:boolean (field-wire-key field)) ; is_stub, active
    (t (kebab->snake (field-slot field)))))

(defun encode-row (record &optional cluster-id)
  (let* ((spec (record-spec-for record))
         (class (record-spec-name spec))
         (row (json-object)))
    (dolist (field (record-spec-fields spec))
      (let* ((kind (field-kind field))
             (value (slot-value record (field-slot field)))
             (column (field-column field)))
        (cond ((eq kind :object-ref)
               (if (entity-object-p value)
                   (setf (gethash "object_qid" row) (object-qid value))
                   (setf (gethash "object_literal" row) (encode-field-value kind value))))
              ((eq kind :timestamp)
               (setf (gethash column row) (or value 'null)
                     (gethash (concatenate 'string column "_wire") row) (or value 'null)))
              (t (setf (gethash column row) (encode-field-value kind value))))))
    (when (eq class 'cluster)
      (setf (gethash "layer_kind" row) (vocab-string (cluster-layer-kind record))))
    (when cluster-id
      (if (eq class 'justification)
          (setf (gethash "cluster_id" row) cluster-id)
          (unless (equal cluster-id (gethash (owner-column class) row))
            (invalid "cluster" "~A belongs outside changeset cluster ~A."
                     (record-wire-name record) cluster-id))))
    row))

(defun decode-row (class text)
  (let ((row (parse-json text))
        (wire (json-object)))
    (dolist (field (record-spec-fields (record-spec-named class)))
      (let ((column (field-column field)))
        (setf (gethash (field-wire-key field) wire)
              (case (field-kind field)
                (:object-ref
                 (let ((qid (gethash "object_qid" row)))
                   (if (json-null-p qid)
                       (gethash "object_literal" row)
                       (json-object "entity" qid))))
                (:timestamp
                 (let ((original (gethash (concatenate 'string column "_wire") row)))
                   (if (stringp original) original (gethash column row))))
                (t (gethash column row))))))
    (when (eq class 'cluster)
      (setf (gethash "layer_kind" wire) (gethash "layer_kind" row)))
    (json->record class wire)))

(defun read-cluster-rows (class cluster-id)
  (let* ((table (record-table class))
         (sql (format nil "SELECT to_jsonb(r)::text FROM ~A r WHERE ~A = $1"
                      table (owner-column class))))
    (loop for text in (pg:query sql cluster-id :column)
          collect (decode-row class text))))

(defun insert-row (class row &optional (conflict-clause ""))
  (let* ((table (record-table class))
         (sql (format nil "INSERT INTO ~A SELECT * FROM jsonb_populate_record(NULL::~A, $1)
                           ~A" table table conflict-clause)))
    (pg:execute sql (json-string row))))

(defun upsert-record (record &optional cluster-id)
  (let* ((spec (record-spec-for record))
         (keys (mapcar #'kebab->snake (record-spec-key-slots spec)))
         (row (encode-row record cluster-id))
         (columns (sort (set-difference (alexandria:hash-table-keys row) keys :test #'equal)
                        #'string<))
         (clause (format nil "ON CONFLICT (~{~A~^, ~}) DO UPDATE SET ~{~A~^, ~}"
                         keys (loop for column in columns
                                    collect (format nil "~A = EXCLUDED.~A" column column)))))
    (insert-row (record-spec-name spec) row clause)))
