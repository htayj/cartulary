(defpackage #:cartulary.postgres
  (:use #:cl #:cartulary.core)
  (:local-nicknames (#:pg #:postmodern))
  (:export #:postgres-backend #:make-postgres-backend))

(in-package #:cartulary.postgres)

(defclass postgres-backend (storage-backend)
  ((database :initarg :database :initform (or (uiop:getenv "PGDATABASE") "cartulary") :reader db-name)
   (user :initarg :user :initform (or (uiop:getenv "PGUSER") "cartulary") :reader db-user)
   (password :initarg :password :initform (or (uiop:getenv "PGPASSWORD") "") :reader db-password)
   (host :initarg :host :initform (or (uiop:getenv "PGHOST") "127.0.0.1") :reader db-host)
   (port :initarg :port :initform (parse-integer (or (uiop:getenv "PGPORT") "55432")) :reader db-port)
   (lock :initform (bt:make-lock "postgres backend connections") :reader db-lock)
   (open-p :initform nil :accessor db-open-p)
   (idle :initform nil :accessor idle-connections)))

(defun make-postgres-backend (&rest initargs &key database user password host port)
  "Use the repository's private service by default. PG* environment variables
and explicit initargs override the connection settings."
  (declare (ignore database user password host port))
  (apply #'make-instance 'postgres-backend initargs))

(defun connect-backend (backend)
  (pg:connect (db-name backend) (db-user backend) (db-password backend)
              (db-host backend) :port (db-port backend) :application-name "cartulary"))

(defmacro with-db-errors (&body body)
  `(handler-case (progn ,@body)
     ((or pg:database-error stream-error) (cause)
       (error 'backend-error :backend "postgres" :cause (princ-to-string cause)
                             :message (princ-to-string cause)))))

(defmethod backend-open ((backend postgres-backend))
  (with-db-errors
    (bt:with-lock-held ((db-lock backend))
      (unless (db-open-p backend)
        (let ((pg:*database* (connect-backend backend)))
          (unwind-protect
               (progn
                 (pg:with-transaction ()
                   ;; Serialize DDL even when separate backend instances start together.
                   (pg:query "SELECT pg_advisory_xact_lock(hashtext('cartulary'), 1)" :none)
                   (pg:execute "SET LOCAL client_min_messages = warning")
                   (pg:execute-file (asdf:system-relative-pathname
                                     "cartulary" "src/backends/postgres/schema.sql")))
                 (push pg:*database* (idle-connections backend))
                 (setf (db-open-p backend) t))
            (unless (db-open-p backend) (pg:disconnect pg:*database*)))))))
  backend)

(defmethod backend-close ((backend postgres-backend))
  (with-db-errors
    (bt:with-lock-held ((db-lock backend))
      (setf (db-open-p backend) nil)
      (loop while (idle-connections backend) do (pg:disconnect (pop (idle-connections backend))))))
  backend)

(defun call-with-backend (backend function)
  ;; Lease one connection per operation. Active calls release their connections
  ;; on exit, so neither open transactions nor sockets are shared by threads.
  (with-db-errors
    (let* ((idle (bt:with-lock-held ((db-lock backend))
                   (unless (db-open-p backend)
                     (error 'backend-error :backend "postgres" :cause "closed" :message "Backend is closed."))
                   (pop (idle-connections backend))))
           (pg:*database* (or idle (connect-backend backend)))
           (completed nil))
      (unwind-protect
           (multiple-value-prog1 (funcall function) (setf completed t))
        (bt:with-lock-held ((db-lock backend))
          (if (and completed (db-open-p backend) (pg:connected-p pg:*database*))
              (push pg:*database* (idle-connections backend))
              (pg:disconnect pg:*database*)))))))

(defmacro with-backend ((backend) &body body)
  `(call-with-backend ,backend (lambda () ,@body)))

(defmethod backend-reset ((backend postgres-backend))
  (with-backend (backend)
    (pg:execute "TRUNCATE clusters, entities, facts, justifications, schema_cards, predicates, rules,
                  source_anchors, competency_questions, cq_resolutions, alignments, synthesis_profiles,
                  derivations, review_events, entity_vectors CASCADE")))

(defmethod list-cluster-records ((backend postgres-backend) &key layer)
  (when layer (check-vocab 'layer-kind layer :field "layer"))
  (with-backend (backend)
    (query-records 'cluster "WHERE $1::text IS NULL OR layer_kind = $1 ORDER BY id"
                   (if layer (vocab-string layer) :null))))

(defmethod load-cluster-snapshot ((backend postgres-backend) cluster-id &key (include-justifications t))
  (with-backend (backend)
    (pg:with-transaction (:repeatable-read-ro)
      (let* ((cluster (or (first (read-cluster-rows 'cluster cluster-id))
                          (error 'cluster-not-found :id cluster-id)))
             (skip (append (unless include-justifications '(justification))
                           (when (typep cluster 'general-cluster) (empty-layer-tables cluster-id)))))
        (apply #'make-cluster-snapshot :cluster cluster
               (loop for (class . slot) in +snapshot-record-slots+
                     unless (member class skip)
                       append (list (alexandria:make-keyword slot)
                                    (read-cluster-rows class cluster-id))))))))

(defun update-cluster-version (changeset)
  (let ((id (changeset-cluster-id changeset))
        (expected (changeset-expected-version changeset))
        (record (changeset-cluster-record changeset)))
    (when (and (zerop expected) record)
      (let ((row (encode-row record id)))
        (setf (gethash "version" row) 0
              (gethash "last_commit" row) 'null)
        (insert-row 'cluster row "ON CONFLICT (id) DO NOTHING")))
    (let ((version (pg:query "UPDATE clusters SET version = version + 1, last_commit = $3
                              WHERE id = $1 AND version = $2 RETURNING version"
                             id expected (changeset-commit-id changeset) :single)))
      (unless version
        (error 'stale-cluster-version :expected expected
               :actual (or (pg:query "SELECT version FROM clusters WHERE id = $1" id :single) 0)))
      (when (and record (plusp expected))
        (let ((existing-layer (pg:query "SELECT layer_kind FROM clusters WHERE id = $1" id :single)))
          (when (and existing-layer (string/= existing-layer (vocab-string (cluster-layer-kind record))))
            (invalid "layer_kind" "The layer kind of ~A cannot change." id)))
        (pg:execute "UPDATE clusters c SET description = r.description, prefix = r.prefix,
                       gate_status = r.gate_status, parent_revision_id = r.parent_revision_id,
                       imported_cluster_ids = r.imported_cluster_ids
                     FROM jsonb_populate_record(NULL::clusters, $2) r WHERE c.id = $1"
                    id (json-string (encode-row record id))))
      version)))

(defun apply-update (cluster-id update)
  (destructuring-bind (op &rest args) update
    (flet ((arg (key) (getf args key))
           (nullable (key) (or (getf args key) :null)))
      (let ((count
              (ecase op
                (:fact-status
                 (pg:execute "UPDATE facts SET status = $3, retracted_at = $4::text::timestamptz,
                                retracted_at_wire = $4, retraction_cause = $5
                              WHERE cluster_id = $1 AND id = $2"
                             cluster-id (arg :fact-id) (vocab-string (arg :status))
                             (nullable :retracted-at) (nullable :cause)))
                (:justification-detail
                 (pg:execute "UPDATE justifications SET detail = $3::jsonb
                              WHERE cluster_id = $1 AND id = $2"
                             cluster-id (arg :justification-id)
                             (if (arg :detail) (json-string (arg :detail)) :null)))
                (:entity-define
                 (let ((entity (arg :entity)))
                   (unless (equal (arg :qid) (entity-qid entity))
                     (invalid "qid" "Cannot change entity identity."))
                   (pg:execute "UPDATE entities e SET canonical_name = r.canonical_name, aliases = r.aliases,
                                  summary = r.summary, type_slug = r.type_slug, meta_kind = r.meta_kind,
                                  is_stub = r.is_stub, tombstoned = r.tombstoned,
                                  created_by = r.created_by, created_at = r.created_at,
                                  created_at_wire = r.created_at_wire
                                FROM jsonb_populate_record(NULL::entities, $3) r
                                WHERE e.cluster_id = $1 AND e.qid = $2"
                               cluster-id (arg :qid) (json-string (encode-row entity cluster-id)))))
                (:entity-aliases
                 (pg:execute "UPDATE entities SET aliases = ARRAY(SELECT jsonb_array_elements_text($3))
                              WHERE cluster_id = $1 AND qid = $2"
                             cluster-id (arg :qid) (json-string (coerce (arg :aliases) 'vector))))
                (:entity-tombstone
                 (pg:execute "UPDATE entities SET tombstoned = $3
                              WHERE cluster_id = $1 AND qid = $2"
                             cluster-id (arg :qid) (if (arg :tombstoned) "true" "false")))
                (:entity-rename
                 (let ((old-qid (arg :old-qid))
                       (new-qid (arg :new-qid))
                       (new-slug (arg :new-slug))
                       (aliases-json (json-string (coerce (arg :aliases) 'vector))))
                   (unless (and (string= (qid-cluster-id old-qid) cluster-id)
                                (string= (qid-cluster-id new-qid) cluster-id)
                                (string= new-qid (make-qid cluster-id new-slug)))
                     (invalid "new_slug" "Rename must stay within cluster ~A." cluster-id))
                   (when (pg:query "SELECT 1 FROM entities WHERE cluster_id = $1 AND qid = $2"
                                   cluster-id new-qid :single)
                     (error 'duplicate-entity :field "new_slug" :existing-qid new-qid
                                              :message (format nil "Entity ~A already exists." new-qid)))
                   ;; entity_vectors has a non-deferrable FK on (cluster_id, qid); drop derived cache row first.
                   (pg:execute "DELETE FROM entity_vectors WHERE cluster_id = $1 AND qid = $2"
                               cluster-id old-qid)
                   (let ((updated (pg:execute "UPDATE entities SET qid = $3, slug = $4,
                                                 aliases = ARRAY(SELECT jsonb_array_elements_text($5))
                                               WHERE cluster_id = $1 AND qid = $2"
                                              cluster-id old-qid new-qid new-slug aliases-json)))
                     (when (plusp updated)
                       (pg:execute "UPDATE facts SET subject = $3 WHERE cluster_id = $1 AND subject = $2"
                                   cluster-id old-qid new-qid)
                       (pg:execute "UPDATE facts SET object_qid = $3 WHERE cluster_id = $1 AND object_qid = $2"
                                   cluster-id old-qid new-qid)
                       (pg:execute "UPDATE alignments SET left_qid = $3 WHERE synth_cluster_id = $1 AND left_qid = $2"
                                   cluster-id old-qid new-qid)
                       (pg:execute "UPDATE alignments SET right_qid = $3 WHERE synth_cluster_id = $1 AND right_qid = $2"
                                   cluster-id old-qid new-qid)
                       (pg:execute "UPDATE alignments SET distinguishing_invariant_qids = array_replace(distinguishing_invariant_qids, $2, $3)
                                    WHERE synth_cluster_id = $1 AND $2 = ANY(distinguishing_invariant_qids)"
                                   cluster-id old-qid new-qid))
                     updated)))
                (:anchor-coverage
                 (pg:execute "UPDATE source_anchors SET coverage_status = $3, scope_rationale = coalesce($4, scope_rationale)
                              WHERE cluster_id = $1 AND id = $2"
                             cluster-id (arg :anchor-id) (vocab-string (arg :status)) (nullable :rationale)))
                (:derivation-status
                 (pg:execute "UPDATE derivations SET status = $3 WHERE synth_cluster_id = $1 AND id = $2"
                             cluster-id (arg :derivation-id) (vocab-string (arg :status))))
                (:profile-active
                 (pg:execute "UPDATE synthesis_profiles SET active = $3 WHERE synth_cluster_id = $1 AND id = $2"
                             cluster-id (arg :profile-id) (if (arg :active) "true" "false")))
                (:cluster-gate
                 (unless (string= (arg :cluster-id) cluster-id)
                   (invalid "cluster" "Gate update for ~A inside a changeset for ~A." (arg :cluster-id) cluster-id))
                 (pg:execute "UPDATE clusters SET gate_status = $3 WHERE id = $1 AND id = $2"
                             cluster-id (arg :cluster-id) (vocab-string (arg :gate-status))))
                (:rule-delete
                 (unless (string= (arg :cluster-id) cluster-id)
                   (invalid "cluster" "Rule delete for ~A inside a changeset for ~A." (arg :cluster-id) cluster-id))
                 (pg:execute "DELETE FROM rules WHERE cluster_id = $1 AND name = $2"
                             cluster-id (arg :name))))))
        (when (zerop count)
          (ecase op
            (:fact-status
             (error 'fact-not-found :id (arg :fact-id)
                                    :message (format nil "Fact ~A does not exist in cluster ~A." (arg :fact-id) cluster-id)))
            ((:entity-define :entity-aliases :entity-tombstone)
             (error 'entity-not-found :id (arg :qid)
                                      :message (format nil "Entity ~A does not exist in cluster ~A." (arg :qid) cluster-id)))
            (:entity-rename
             (error 'entity-not-found :id (arg :old-qid)
                                      :message (format nil "Entity ~A does not exist in cluster ~A." (arg :old-qid) cluster-id)))
            (:justification-detail
             (error 'not-found :kind "justification" :id (arg :justification-id)
                               :message (format nil "Justification ~A does not exist in cluster ~A." (arg :justification-id) cluster-id)))
            (:anchor-coverage
             (error 'not-found :kind "source-anchor" :id (arg :anchor-id)
                               :message (format nil "Anchor ~A does not exist in cluster ~A." (arg :anchor-id) cluster-id)))
            (:derivation-status
             (error 'not-found :kind "derivation" :id (arg :derivation-id)
                               :message (format nil "Derivation ~A does not exist in cluster ~A." (arg :derivation-id) cluster-id)))
            (:profile-active
             (error 'not-found :kind "synthesis-profile" :id (arg :profile-id)
                               :message (format nil "Synthesis profile ~A does not exist in cluster ~A." (arg :profile-id) cluster-id)))
            (:cluster-gate
             (error 'cluster-not-found :id cluster-id
                                       :message (format nil "Cluster ~A does not exist." cluster-id)))
            (:rule-delete
             (error 'not-found :kind "rule" :id (arg :name)
                               :message (format nil "Rule ~A does not exist in cluster ~A." (arg :name) cluster-id)))))))))

(defmethod commit-changeset ((backend postgres-backend) changeset)
  ;; Replicas queue per cluster on a transaction-scoped advisory lock; the version CAS still
  ;; decides which commit wins.
  (with-backend (backend)
    (pg:with-transaction (:read-committed-rw)
      (pg:query "SELECT pg_advisory_xact_lock(hashtext($1))" (changeset-cluster-id changeset) :none)
      (let ((version (update-cluster-version changeset))
            (id (changeset-cluster-id changeset)))
        (insert-records (changeset-inserts changeset) id)
        (dolist (record (changeset-upserts changeset))
          (upsert-record record id))
        (dolist (update (changeset-updates changeset))
          (apply-update id update))
        (pg:query "SELECT pg_notify('cartulary_cluster', $1)"
                  (json-string (json-object "cluster" id
                                            "version" version
                                            "commit_id" (changeset-commit-id changeset)
                                            "agent_id" (or (changeset-agent-id changeset) 'null)
                                            "timestamp" (changeset-created-at changeset)))
                  :none)
        version))))

(defmethod replace-cluster-snapshot ((backend postgres-backend) cluster-id snapshot &key (if-exists :error))
  (check-cluster-id cluster-id)
  (check-vocab 'import-if-exists if-exists :field "if_exists")
  (let* ((cluster (snapshot-cluster snapshot))
         (version (max 1 (cluster-version cluster))))
    (unless (string= (cluster-id cluster) cluster-id)
      (invalid "cluster" "Snapshot cluster ~A does not match target cluster ~A."
               (cluster-id cluster) cluster-id))
    (with-backend (backend)
      (pg:with-transaction (:read-committed-rw)
        (pg:query "SELECT pg_advisory_xact_lock(hashtext($1))" cluster-id :none)
        (let ((exists (pg:query "SELECT 1 FROM clusters WHERE id = $1" cluster-id :single)))
          (when (and exists (eq if-exists :error))
            (invalid "cluster" "Cluster ~A already exists." cluster-id))
          (when exists
            (dolist (stmt '("DELETE FROM entity_vectors WHERE cluster_id = $1"
                            "DELETE FROM derivations WHERE synth_cluster_id = $1"
                            "DELETE FROM alignments WHERE synth_cluster_id = $1"
                            "DELETE FROM synthesis_profiles WHERE synth_cluster_id = $1"
                            "DELETE FROM cq_resolutions WHERE cluster_id = $1"
                            "DELETE FROM justifications WHERE cluster_id = $1"
                            "DELETE FROM facts WHERE cluster_id = $1"
                            "DELETE FROM entities WHERE cluster_id = $1"
                            "DELETE FROM schema_cards WHERE cluster_id = $1"
                            "DELETE FROM predicates WHERE cluster_id = $1"
                            "DELETE FROM rules WHERE cluster_id = $1"
                            "DELETE FROM source_anchors WHERE cluster_id = $1"))
              (pg:execute stmt cluster-id)))
          (let ((row (encode-row cluster cluster-id)))
            (setf (gethash "version" row) version)
            (insert-row 'cluster row
                        "ON CONFLICT (id) DO UPDATE SET
                           description = EXCLUDED.description,
                           prefix = EXCLUDED.prefix,
                           layer_kind = EXCLUDED.layer_kind,
                           gate_status = EXCLUDED.gate_status,
                           version = EXCLUDED.version,
                           last_commit = EXCLUDED.last_commit,
                           parent_revision_id = EXCLUDED.parent_revision_id,
                           imported_cluster_ids = EXCLUDED.imported_cluster_ids,
                           created_at = EXCLUDED.created_at,
                           created_at_wire = EXCLUDED.created_at_wire"))
          (let ((inserts '())
                (upserts '()))
            (loop for (class-name . slot) in +snapshot-record-slots+
                  do (if (member class-name +upsert-record-types+)
                         (setf upserts (append upserts (slot-value snapshot slot)))
                         (setf inserts (append inserts (slot-value snapshot slot)))))
            (when inserts (insert-records inserts cluster-id))
            (dolist (record upserts) (upsert-record record cluster-id)))
          (pg:query "SELECT pg_notify('cartulary_cluster', $1)"
                    (json-string (json-object "cluster" cluster-id
                                              "version" version
                                              "action" "replace_snapshot"
                                              "timestamp" (now-timestamp)))
                    :none)
          version)))))

(defmethod ensure-competency-pack ((backend postgres-backend) (pack competency-pack))
  (with-backend (backend)
    (pg:with-transaction ()
      (dolist (question (competency-pack-questions pack))
        (check-type question competency-question)
        (upsert-record question))))
  pack)

(defmethod list-events ((backend postgres-backend) &key since cluster-id limit)
  (when limit
    (unless (and (integerp limit) (>= limit 0))
      (invalid "limit" "~S is not a non-negative integer." limit)))
  (with-backend (backend)
    (query-records 'event "WHERE ($1::timestamptz IS NULL OR created_at > $1)
                             AND ($2::text IS NULL OR cluster_id = $2)
                           ORDER BY created_at, id LIMIT $3"
                   (or since :null) (or cluster-id :null) (or limit :null))))

(defmethod store-entity-vectors ((backend postgres-backend) cluster-id model rows)
  (with-backend (backend)
    (pg:with-transaction ()
      (loop for (qid hash embedding) in rows do
        (unless (typep embedding '(simple-array single-float (384)))
          (invalid "embedding" "Expected 384 single-floats for ~A." qid))
        (pg:execute "INSERT INTO entity_vectors (cluster_id, qid, model, text_hash, embedding)
                     VALUES ($1, $2, $3, $4, $5::vector)
                     ON CONFLICT (cluster_id, model, qid) DO UPDATE
                     SET text_hash = EXCLUDED.text_hash, embedding = EXCLUDED.embedding"
                    cluster-id qid model hash (json-string embedding)))))
  (length rows))

(defmethod load-entity-vectors ((backend postgres-backend) cluster-id model)
  (with-backend (backend)
    (let* ((rows (pg:query "SELECT qid, embedding::real[], text_hash FROM entity_vectors
                            WHERE cluster_id = $1 AND model = $2 ORDER BY qid" cluster-id model))
           (matrix (make-array (* 384 (length rows)) :element-type 'single-float))
           (qids (loop for (qid embedding) in rows for offset from 0 by 384
                       do (replace matrix embedding :start1 offset)
                       collect qid)))
      (values qids matrix (map 'simple-vector #'third rows)))))
