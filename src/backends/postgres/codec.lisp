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
    (rule "rules")
    (event "review_events")))

(defun owner-column (class)
  (case class
    (cluster "id")
    ((alignment synthesis-profile derivation) "synth_cluster_id")
    (t "cluster_id")))

(defun field-column (field)
  (cond ((string= (field-wire-key field) "unique") "is_unique")
        ((eq (field-kind field) :boolean) (field-wire-key field)) ; is_stub, active, read_only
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

;;; Generate the SQL projection and its positional row reader from the same
;;; field declarations. Rows have already crossed the validation boundary at
;;; commit. Read them straight into a fresh instance, including nullable slots.
(defun select-column (field)
  (let ((kind (field-kind field)) (column (field-column field)))
    (cond ((eq kind :object-ref) "object_qid, object_literal::text")
          ((member kind '(:unit-interval :number)) (format nil "~A::float8, scale(~A)" column column))
          ((eq kind :timestamp)
           (format nil "coalesce(~A_wire, to_json(~A) #>> '{}')" column column))
          ((equal kind '(:list :uuid)) (format nil "~A::text[]" column))
          ((member kind '(:uuid :json :weights)) (format nil "~A::text" column))
          (t column))))

(defun record-projection (class)
  (format nil "~:[~;layer_kind, ~]~{~A~^, ~}" (eq class 'cluster)
          (mapcar #'select-column (record-spec-fields (record-spec-named class)))))

(declaim (inline nullable-column))
(defun nullable-column (value) (unless (eq value :null) value))

(defun literal-column (text)
  (let ((parsed (parse-json text)))
    (if (and (eq (gethash "absent" parsed) t) (= (hash-table-count parsed) 1))
        (make-absent-object)
        (let ((datatype (gethash "datatype" parsed)))
          (list :literal (gethash "literal" parsed)
                (when datatype (parse-vocab 'literal-datatype datatype)))))))

;; The default cl-postgres text reader grows a vector one character at a
;; time. PostgreSQL sends a byte length, so read each UTF-8 field in bulk.
(defvar *text-buffer*)
(declaim (type (simple-array (unsigned-byte 8) (*)) *text-buffer*))
(defun read-text-column (stream length)
  (declare (type fixnum length) (optimize (speed 3)))
  (when (> length (length *text-buffer*))
    (setf *text-buffer* (make-array length :element-type '(unsigned-byte 8))))
  (sb-sys:read-n-bytes stream *text-buffer* 0 length)
  (let ((result (make-string length :element-type 'base-char)))
    (dotimes (i length result)
      (let ((byte (aref *text-buffer* i)))
        (when (>= byte 128)
          (return (sb-ext:octets-to-string *text-buffer* :end length :external-format :utf-8)))
        (setf (schar result i) (code-char byte))))))

(defparameter *record-readtable*
  (let ((table (cl-postgres:copy-sql-readtable)))
    (cl-postgres:set-sql-reader cl-postgres-oid:+text+ #'read-text-column :binary-p t :table table)
    table))

(defmacro define-record-readers (&rest classes)
  (labels ((reader-name (class) (alexandria:symbolicate class '-row-reader))
           (field-expression (field next)
             (let ((kind (field-kind field)) (value (funcall next)))
               (cond ((eq kind :object-ref)
                      `(let ((qid ,value) (literal ,(funcall next)))
                         (if (eq qid :null) (literal-column literal) (list :entity qid))))
                     ((and (consp kind) (eq :keyword (car kind)))
                      `(let ((value ,value))
                         (unless (eq value :null)
                           (or (cdr (assoc value ',(loop for k in (vocabulary-members (second kind))
                                                         collect (cons (vocab-string k) k)) :test #'string=))
                               (invalid ,(field-wire-key field) "Unknown stored value ~S." value)))))
                     ((and (consp kind) (eq :list (car kind)))
                      (if (consp (second kind))
                          `(decode-field-value ',kind ,value ,(field-wire-key field))
                          `(coerce ,value 'list)))
                     ((member kind '(:json :weights))
                      `(let ((text ,value))
                         (unless (eq text :null)
                           (decode-field-value ',kind (parse-json text) ,(field-wire-key field)))))
                     ((member kind '(:unit-interval :number))
                      `(let ((n ,value) (scale ,(funcall next))) (if (zerop scale) (round n) n)))
                     (t `(nullable-column ,value))))))
    `(progn
       ,@(loop for class in classes collect
               (let ((i -1))
                 (flet ((next () `(cl-postgres:next-field (aref fields ,(incf i)))))
                   `(cl-postgres:def-row-reader ,(reader-name class) (fields)
                      (loop while (cl-postgres:next-row)
                            collect (let ((record
                                           (allocate-instance
                                            ,(if (eq class 'cluster)
                                                 `(find-class (layer-kind-cluster-class
                                                               (parse-vocab 'layer-kind ,(next))))
                                                 `(load-time-value (find-class ',class))))))
                                      ,@(loop for field in (record-spec-fields (record-spec-named class))
                                              collect `(setf (slot-value record ',(field-slot field))
                                                             ,(field-expression field #'next)))
                                      record))))))
       (defun query-records (class clause &rest arguments)
         (let ((cl-postgres:*sql-readtable* *record-readtable*)
               (*text-buffer* (make-array 256 :element-type '(unsigned-byte 8)))
               (sql (format nil "SELECT ~A FROM ~A ~A" (record-projection class)
                            (record-table class) clause)))
           (cl-postgres:prepare-query pg:*database* "" sql arguments)
           (cl-postgres:exec-prepared pg:*database* "" arguments
                                      (ecase class
                                        ,@(loop for class in classes
                                                collect `(,class #',(reader-name class))))))))))

(define-record-readers cluster entity fact justification schema-card predicate-def
                       source-anchor competency-question cq-resolution alignment
                       synthesis-profile derivation rule event)

(defparameter *layer-tables* '(source-anchor cq-resolution alignment synthesis-profile derivation))

(defun empty-layer-tables (id)
  ;; Direct backend clients can persist these records in a general cluster.
  ;; Probe all five indexes together so cold loads skip only empty tables.
  (let ((sql (load-time-value
              (format nil "SELECT ~{~A~^, ~}"
                      (loop for class in *layer-tables*
                            collect (format nil "EXISTS (SELECT FROM ~A WHERE ~A = $1)"
                                            (record-table class) (owner-column class)))))))
    (loop for class in *layer-tables* for populated in (pg:query sql id :row)
          unless populated collect class)))

(defun read-cluster-rows (class cluster-id)
  (sort (query-records class (format nil "WHERE ~A = $1" (owner-column class)) cluster-id)
        #'string< :key #'record-sort-key))

(defun insert-records (records cluster-id)
  (let ((groups (make-hash-table)))
    (dolist (record records)
      (push (encode-row record cluster-id)
            (gethash (record-spec-name (record-spec-for record)) groups)))
    (dolist (class +insert-record-types+)
      (alexandria:when-let ((rows (gethash class groups)))
        (let ((table (record-table class)))
          (pg:execute (format nil "INSERT INTO ~A SELECT * FROM jsonb_populate_recordset(NULL::~A, $1)"
                              table table)
                      (json-string (coerce (nreverse rows) 'vector))))))))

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
