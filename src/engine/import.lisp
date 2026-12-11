(in-package #:cartulary.engine)

;;; Cluster import, snapshot retargeting, and Joshua derivation import

(defun remap-import-uuid (id target-cluster-id)
  (when id
    (make-uuid-v5 (format nil "import:~A:~A" target-cluster-id id))))

(defun remap-import-detail (detail target-cluster-id anchor-id-set)
  (if (not (hash-table-p detail))
      (copy-field-value detail)
      (let ((copy (copy-field-value detail)))
        (multiple-value-bind (aids present) (gethash "anchor_ids" copy)
          (when (and present (or (vectorp aids) (listp aids)))
            (setf (gethash "anchor_ids" copy)
                  (map 'vector
                       (lambda (a)
                         (if (and (stringp a) (gethash a anchor-id-set))
                             (remap-import-uuid a target-cluster-id)
                             a))
                       aids))))
        copy)))

(defun retarget-snapshot-cluster (snapshot target-cluster-id)
  "Prepare SNAPSHOT for import into TARGET-CLUSTER-ID.
When TARGET-CLUSTER-ID equals the snapshot's cluster id, preserves all IDs verbatim.
When importing into a different cluster id, rewrites own cluster references/QIDs and
deterministically remaps internal UUIDs so PostgreSQL primary keys never collide."
  (let* ((source-cluster (snapshot-cluster snapshot))
         (source-id (cluster-id source-cluster)))
    (when (string= source-id target-cluster-id)
      (let ((cluster (copy-record-with source-cluster
                                       :version (max 1 (cluster-version source-cluster)))))
        (return-from retarget-snapshot-cluster
          (apply #'make-cluster-snapshot :cluster cluster
                 (loop for (nil . slot) in +snapshot-record-slots+
                       append (list (alexandria:make-keyword slot)
                                    (mapcar #'copy-record (slot-value snapshot slot))))))))
    (let ((fact-ids (make-hash-table :test 'equal))
          (anchor-ids (make-hash-table :test 'equal)))
      (dolist (f (snapshot-facts snapshot)) (setf (gethash (fact-id f) fact-ids) t))
      (dolist (a (snapshot-anchors snapshot)) (setf (gethash (source-anchor-id a) anchor-ids) t))
      (labels ((rq (qid)
                 (if (and qid (valid-qid-p qid) (string= (qid-cluster-id qid) source-id))
                     (make-qid target-cluster-id (qid-slug qid))
                     qid))
               (ru (id) (remap-import-uuid id target-cluster-id))
               (r-ant (ant) (if (gethash ant fact-ids) (ru ant) ant))
               (r-obj (obj)
                 (cond ((entity-object-p obj) (make-entity-object (rq (object-qid obj))))
                       ((absent-object-p obj) (make-absent-object))
                       (t (list :literal (copy-field-value (object-literal-value obj))
                                (object-literal-datatype obj)))))
               (retarget-record (rec)
                 (typecase rec
                   (entity
                    (copy-record-with rec
                                      :cluster-id target-cluster-id
                                      :qid (make-qid target-cluster-id (entity-slug rec))))
                   (fact
                    (copy-record-with rec
                                      :id (ru (fact-id rec))
                                      :cluster-id target-cluster-id
                                      :subject (rq (fact-subject rec))
                                      :object (r-obj (fact-object rec))
                                      :anchor-ids (mapcar #'ru (fact-anchor-ids rec))
                                      :retraction-cause (ru (fact-retraction-cause rec))))
                   (justification
                    (copy-record-with rec
                                      :id (ru (justification-id rec))
                                      :fact-id (ru (justification-fact-id rec))
                                      :antecedents (mapcar #'r-ant (justification-antecedents rec))
                                      :out-antecedents (mapcar #'r-ant (justification-out-antecedents rec))
                                      :detail (remap-import-detail (justification-detail rec)
                                                                   target-cluster-id anchor-ids)))
                   ((or schema-card predicate-def rule)
                    (copy-record-with rec :cluster-id target-cluster-id))
                   (source-anchor
                    (copy-record-with rec
                                      :id (ru (source-anchor-id rec))
                                      :cluster-id target-cluster-id))
                   (cq-resolution
                    (copy-record-with rec
                                      :cluster-id target-cluster-id
                                      :supporting-fact-ids (mapcar #'ru (cq-resolution-supporting-fact-ids rec))))
                   (alignment
                    (copy-record-with rec
                                      :id (ru (alignment-id rec))
                                      :synth-cluster-id target-cluster-id
                                      :left-qid (rq (alignment-left-qid rec))
                                      :right-qid (rq (alignment-right-qid rec))
                                      :distinguishing-invariant-qids
                                      (mapcar #'rq (alignment-distinguishing-invariant-qids rec))))
                   (synthesis-profile
                    (copy-record-with rec
                                      :id (ru (synthesis-profile-id rec))
                                      :synth-cluster-id target-cluster-id))
                   (derivation
                    (copy-record-with rec
                                      :id (ru (derivation-id rec))
                                      :lineage-id (ru (derivation-lineage-id rec))
                                      :synth-cluster-id target-cluster-id
                                      :profile-id (ru (derivation-profile-id rec))
                                      :source-qids (mapcar #'rq (derivation-source-qids rec))
                                      :target-qids (mapcar #'rq (derivation-target-qids rec))
                                      :dropped-invariant-qids (mapcar #'rq (derivation-dropped-invariant-qids rec))
                                      :added-invariant-qids (mapcar #'rq (derivation-added-invariant-qids rec))
                                      :by-qids (mapcar #'rq (derivation-by-qids rec))
                                      :connects-qids (mapcar #'rq (derivation-connects-qids rec))
                                      :jtms-fact-id (ru (derivation-jtms-fact-id rec))
                                      :supersedes-id (ru (derivation-supersedes-id rec))))
                   (t (copy-record rec)))))
        (let ((cluster (copy-record-with source-cluster
                                         :id target-cluster-id
                                         :version (max 1 (cluster-version source-cluster))
                                         :last-commit (ru (cluster-last-commit source-cluster)))))
          (apply #'make-cluster-snapshot :cluster cluster
                 (loop for (nil . slot) in +snapshot-record-slots+
                       append (list (alexandria:make-keyword slot)
                                    (mapcar #'retarget-record (slot-value snapshot slot))))))))))

(defun import-joshua-derivations-into-cluster (kb cluster-id source &key agent-id)
  "Parse S-expression Joshua derivations and commit them as real facts + :support :rule justifications
into target CLUSTER-ID, respecting JTMS positive and out-antecedent labeling."
  (let ((derivations (parse-joshua-derivations source cluster-id)))
    (with-cluster-transaction (kb cluster-id state)
      (check-revision-mutable kb (state-cluster state))
      (let* ((wm (state-wm state))
             (jtms (state-jtms state))
             (now (now-timestamp))
             (changeset (make-changeset :cluster-id cluster-id
                                        :expected-version (state-version state)
                                        :agent-id agent-id))
             (created-entities '())
             (new-facts '())
             (new-justs '())
             (pending-fact-by-triple (make-hash-table :test 'equal)))
        ;; Ensure all referenced own-cluster entities exist (auto-stubbing missing ones)
        (flet ((ensure-stub (qid)
                 (when (and qid (own-qid-p wm qid)
                            (null (gethash qid (wm-entities wm)))
                            (not (member qid created-entities :test #'string=)))
                   (changeset-insert changeset
                                     (make-entity :cluster-id cluster-id :slug (qid-slug qid) :stub-p t
                                                  :created-by agent-id :created-at now))
                   (push qid created-entities))))
          (dolist (d derivations)
            (ensure-stub (getf d :subject))
            (alexandria:when-let ((oqid (object-qid (getf d :object))))
              (ensure-stub oqid))))
        ;; Create facts (or reuse existing live matching facts) and attach :support :rule justifications
        (dolist (d derivations)
          (let* ((subj (getf d :subject))
                 (pred (getf d :predicate))
                 (obj (getf d :object))
                 (okey (object-ref-key obj))
                 (tkey (list subj pred okey))
                 (existing-live (or (gethash tkey pending-fact-by-triple)
                                    (find okey (wm-facts-about wm subj pred)
                                          :key #'fact-object-key :test #'string=)))
                 (fact (or existing-live
                           (let ((f (make-instance 'fact
                                                   :id (make-uuid-v7)
                                                   :cluster-id cluster-id
                                                   :subject subj
                                                   :predicate pred
                                                   :object obj
                                                   :status :active
                                                   :asserted-by (or agent-id (format nil "rule:~A" (getf d :rule)))
                                                   :source-ref (getf d :source-ref)
                                                   :confidence (getf d :confidence)
                                                   :created-at now)))
                             (setf (gethash tkey pending-fact-by-triple) f)
                             (push f new-facts)
                             (cartulary.jtms:add-fact-node jtms f)
                             f)))
                 (just (make-instance 'justification
                                      :id (make-uuid-v7)
                                      :fact-id (fact-id fact)
                                      :support :rule
                                      :rule-name (getf d :rule)
                                      :antecedents (copy-list (getf d :antecedents))
                                      :out-antecedents (copy-list (getf d :out-antecedents))
                                      :detail (json-object "source_ref" (getf d :source-ref)
                                                           "asserted_by" (or agent-id 'null)
                                                           "imported_format" "joshua-derivations")
                                      :created-at now)))
            (push just new-justs)
            (cartulary.jtms:add-justification-record jtms just)))
        ;; Relabel JTMS so newly derived facts get their accurate initial status (:active vs :retracted/:blocked)
        (cartulary.jtms:relabel jtms)
        (setf new-facts (nreverse new-facts)
              new-justs (nreverse new-justs))
        (dolist (f new-facts)
          (multiple-value-bind (status cause) (cartulary.jtms:projected-status jtms (fact-id f))
            (setf (fact-status f) status)
            (when (eq status :retracted)
              (setf (fact-retracted-at f) now
                    (fact-retraction-cause f) cause)))
          (changeset-insert changeset f))
        (dolist (j new-justs)
          (changeset-insert changeset j))
        (changeset-insert changeset
                          (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id
                                                :kind :tell :actor agent-id :created-at now
                                                :payload (json-object "action" "import_joshua_derivations"
                                                                      "fact_ids" (coerce (mapcar #'fact-id new-facts) 'vector)
                                                                      "created_entities" (coerce (sort created-entities #'string<) 'vector)
                                                                      "cluster_version" (1+ (state-version state)))))
        (let ((new-state (commit-to-state kb state changeset)))
          (alexandria:when-let ((resolver (kb-resolver kb)))
            (when created-entities
              (let ((records (remove nil (mapcar (lambda (qid) (gethash qid (wm-entities (state-wm new-state))))
                                                 created-entities))))
                (when records (note-entities resolver (kb-backend kb) cluster-id records)))))
          (list :cluster (state-cluster new-state)
                :imported-counts (json-object
                                  "entities" (length created-entities)
                                  "facts" (length new-facts)
                                  "justifications" (length new-justs)
                                  "schema_cards" 0
                                  "predicate_defs" 0
                                  "anchors" 0
                                  "rules" 0)))))))

(defmethod import-cluster ((kb knowledge-base) cluster-id snapshot
                           &key (if-exists :error) (format :jsonl) agent-id)
  (let* ((cluster-id (check-cluster-id cluster-id :field "cluster"))
         (fmt (as-vocab 'import-format (or format :jsonl) "format")))
    (when (eq fmt :joshua-derivations)
      (unless (or (stringp snapshot) (streamp snapshot))
        (invalid "data" "Joshua derivations import requires a string or stream."))
      (return-from import-cluster
        (import-joshua-derivations-into-cluster kb cluster-id snapshot :agent-id agent-id)))
    (let* ((policy (as-vocab 'import-if-exists (or if-exists :error) "if_exists"))
           (parsed (cond ((typep snapshot 'cluster-snapshot) snapshot)
                         ((and (eq fmt :lisp) (or (stringp snapshot) (streamp snapshot)))
                          (lisp->snapshot snapshot))
                         ((and (eq fmt :statice-dump) (or (stringp snapshot) (streamp snapshot)))
                          (statice-dump->snapshot snapshot))
                         ((or (stringp snapshot) (streamp snapshot))
                          (handler-case (jsonl->snapshot snapshot)
                            (com.inuoe.jzon:json-parse-error (e)
                              (invalid "jsonl" "Invalid JSONL snapshot: ~A" e))))
                         (t (invalid "jsonl" "Expected a CLUSTER-SNAPSHOT, string, or stream."))))
           (prepared (retarget-snapshot-cluster parsed cluster-id)))
      (with-cluster-lock (kb cluster-id)
        (replace-cluster-snapshot (kb-backend kb) cluster-id prepared :if-exists policy)
        (drop-cluster-state kb cluster-id)
        (alexandria:when-let ((resolver (kb-resolver kb)))
          (drop-cluster-index resolver cluster-id))
        (let* ((state (ensure-cluster-state kb cluster-id))
               (snap (state-snapshot state)))
          (list :cluster (state-cluster state)
                :imported-counts (json-object
                                  "entities" (length (snapshot-entities snap))
                                  "facts" (length (snapshot-facts snap))
                                  "justifications" (length (snapshot-justifications snap))
                                  "schema_cards" (length (snapshot-schema-cards snap))
                                  "predicate_defs" (length (snapshot-predicate-defs snap))
                                  "anchors" (length (snapshot-anchors snap))
                                  "rules" (length (snapshot-rules snap)))))))))
