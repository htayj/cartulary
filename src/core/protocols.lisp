(in-package #:cartulary.core)

;;; storage-backend (ACTION_PLAN §2.1)

(defclass storage-backend () ()
  (:documentation "Durable store for clusters. Methods must be safe to call from any gateway thread."))

(defgeneric backend-open (backend)
  (:documentation "Connect and ensure schema/vocabulary. Idempotent."))

(defgeneric backend-close (backend))

(defgeneric backend-reset (backend)
  (:documentation "Drop all data. Tests and benchmarks only."))

(defgeneric list-cluster-records (backend &key layer)
  (:documentation "→ list of CLUSTER, optionally restricted to LAYER (a layer-kind)."))

(defgeneric load-cluster-snapshot (backend cluster-id &key include-justifications)
  (:documentation "→ CLUSTER-SNAPSHOT, or signal CLUSTER-NOT-FOUND."))

(defgeneric commit-changeset (backend changeset)
  (:documentation "Apply CHANGESET atomically with a compare-and-swap on the cluster version.
→ the new version, or signal STALE-CLUSTER-VERSION without writing anything."))

(defgeneric ensure-competency-pack (backend pack)
  (:documentation "Idempotently upsert the global questions of COMPETENCY-PACK."))

(defgeneric list-events (backend &key since cluster-id limit)
  (:documentation "→ EVENTs created after timestamp SINCE, oldest first."))

(defgeneric store-entity-vectors (backend cluster-id model rows)
  (:documentation "ROWS: list of (qid text-hash (simple-array single-float (384))). Derived cache, unversioned."))

(defgeneric load-entity-vectors (backend cluster-id model)
  (:documentation "→ (values qids matrix text-hashes): MATRIX is a row-major (simple-array single-float (*)) of n×dimension; TEXT-HASHES is a sequence of the stored text-hash strings, parallel to QIDS."))

(defvar *export-events* nil
  "Optional list of review EVENT records for the exported cluster, used by since-revision filtering.")

(defgeneric export-cluster (backend cluster-id format stream
                            &key include-justifications status encoding
                                 subgraph hops closed since-revision
                                 dedup-anchors justifications profile mode tms)
  (:documentation "Write cluster CLUSTER-ID to STREAM as FORMAT (:jsonl, :trig, :statice, or :joshua)."))

(defgeneric write-snapshot (format snapshot stream
                            &key include-justifications status encoding
                                 subgraph hops closed since-revision
                                 dedup-anchors justifications profile mode tms)
  (:documentation "Serialize SNAPSHOT. Core provides :jsonl, :trig, :statice, and :joshua."))

(defgeneric replace-cluster-snapshot (backend cluster-id snapshot &key if-exists)
  (:documentation "Atomically create or replace CLUSTER-ID with SNAPSHOT.
IF-EXISTS is :error or :replace. Returns the persisted cluster version."))

;;; In-process cluster version-change notifications (all backends)

(defvar *cluster-change-listeners-lock* (bt:make-lock "cluster-change-listeners"))
(defvar *cluster-change-listeners* '())

(defun register-cluster-change-listener (fn)
  "Register FN (cluster-id version &key commit-id agent-id action) to run after cluster commits."
  (check-type fn function)
  (bt:with-lock-held (*cluster-change-listeners-lock*)
    (pushnew fn *cluster-change-listeners*))
  fn)

(defun unregister-cluster-change-listener (fn)
  (bt:with-lock-held (*cluster-change-listeners-lock*)
    (setf *cluster-change-listeners* (delete fn *cluster-change-listeners*)))
  nil)

(defun notify-cluster-change (cluster-id version &key commit-id agent-id action)
  (let ((listeners (bt:with-lock-held (*cluster-change-listeners-lock*)
                     (copy-list *cluster-change-listeners*))))
    (dolist (fn listeners)
      (ignore-errors
        (funcall fn cluster-id version :commit-id commit-id :agent-id agent-id :action action)))))

(defmethod commit-changeset :around ((backend storage-backend) changeset)
  (let ((version (call-next-method)))
    (notify-cluster-change (changeset-cluster-id changeset) version
                           :commit-id (changeset-commit-id changeset)
                           :agent-id (changeset-agent-id changeset))
    version))

(defmethod replace-cluster-snapshot :around ((backend storage-backend) cluster-id snapshot &key if-exists)
  (declare (ignore if-exists))
  (let ((version (call-next-method)))
    (notify-cluster-change cluster-id version :action "replace_snapshot")
    version))

(defmethod export-cluster ((backend storage-backend) cluster-id format stream
                           &key (include-justifications t include-justifications-p)
                                status encoding subgraph (hops 0) (closed t)
                                since-revision dedup-anchors justifications
                                profile mode tms)
  (let* ((fmt (check-vocab 'export-format format :field "format"))
         (load-justs (cond ((eq justifications :false) nil)
                           ((member justifications '(:true :auto)) t)
                           (include-justifications-p include-justifications)
                           (t t)))
         (*export-events* (when since-revision
                            (list-events backend :cluster-id cluster-id))))
    (write-snapshot fmt
                    (load-cluster-snapshot backend cluster-id
                                           :include-justifications load-justs)
                    stream
                    :include-justifications load-justs
                    :status status
                    :encoding encoding
                    :subgraph subgraph
                    :hops hops
                    :closed closed
                    :since-revision since-revision
                    :dedup-anchors dedup-anchors
                    :justifications justifications
                    :profile profile
                    :mode mode
                    :tms tms)))

;;; entity-resolver (ACTION_PLAN §2.2)

(defclass entity-resolver () ()
  (:documentation "Ranks fuzzy duplicate candidates; exact matches are the engine's job."))

(defgeneric resolver-name (resolver)
  (:documentation "→ \"lexical\", \"embedding\" or \"union\"."))

(defgeneric index-cluster (resolver backend snapshot)
  (:documentation "Full (re)build of the per-cluster index when a cluster-state loads."))

(defgeneric note-entities (resolver backend cluster-id entities)
  (:documentation "Incremental index update after a commit."))

(defgeneric drop-cluster-index (resolver cluster-id))

(defgeneric resolve-candidates (resolver cluster-id query &key aliases type-slug limit)
  (:documentation "→ (values list-of-CANDIDATE degraded-p), best first."))

(define-record candidate () (:wire-name "candidate" :key (qid))
  (qid :qid :required t)
  (score :unit-interval :required t)
  (match-kind (:keyword match-kind) :required t)
  (matched-text :string))

(defclass union-resolver (entity-resolver)
  ((members :initarg :members :reader union-resolver-members))
  (:documentation "Hybrid escape hatch: queries every member and keeps each QID's best score."))

(defun make-union-resolver (&rest members)
  (make-instance 'union-resolver :members members))

(defmethod resolver-name ((resolver union-resolver)) "union")

(defmethod index-cluster ((resolver union-resolver) backend snapshot)
  (dolist (member (union-resolver-members resolver))
    (index-cluster member backend snapshot)))

(defmethod note-entities ((resolver union-resolver) backend cluster-id entities)
  (dolist (member (union-resolver-members resolver))
    (note-entities member backend cluster-id entities)))

(defmethod drop-cluster-index ((resolver union-resolver) cluster-id)
  (dolist (member (union-resolver-members resolver))
    (drop-cluster-index member cluster-id)))

(defmethod resolve-candidates ((resolver union-resolver) cluster-id query
                               &key aliases type-slug (limit 5))
  (let ((best (make-hash-table :test 'equal))
        (degraded nil))
    (dolist (member (union-resolver-members resolver))
      (multiple-value-bind (candidates member-degraded)
          (resolve-candidates member cluster-id query
                              :aliases aliases :type-slug type-slug :limit limit)
        (when member-degraded (setf degraded t))
        (dolist (candidate candidates)
          (let ((current (gethash (candidate-qid candidate) best)))
            (when (or (null current) (> (candidate-score candidate) (candidate-score current)))
              (setf (gethash (candidate-qid candidate) best) candidate))))))
    (let ((ranked (sort (alexandria:hash-table-values best)
                        (lambda (a b)
                          (or (> (candidate-score a) (candidate-score b))
                              (and (= (candidate-score a) (candidate-score b))
                                   (string< (candidate-qid a) (candidate-qid b))))))))
      (values (subseq ranked 0 (min limit (length ranked))) degraded))))

;;; Findings (rule output; recomputed, never persisted)

(define-record finding () (:wire-name "finding" :key (kind cluster-id))
  (kind (:keyword finding-kind) :required t)
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (severity (:keyword severity) :initform :blocking :required t)
  (subjects (:list :qid))
  (detail :json))

;;; Protocol of Inference (ACTION_PLAN §2.3)

(defgeneric tell (kb cluster assertions &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (:documentation "Assert ASSERTIONS into CLUSTER. Guards are :before methods specialized on the cluster's layer class."))

(defgeneric untell (kb cluster fact-id &key agent-id reason expected-version)
  (:documentation "Retract premise FACT-ID and cascade through the JTMS."))

(defgeneric mutate (kb cluster &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (:documentation "Atomically retract UNTELLS, define/update ENTITIES, assert FACTS, and tombstone DELETES in one changeset."))

(defgeneric unjustify (kb cluster justification-id &key expected-version agent-id reason)
  (:documentation "Disable one justification record without permanently retracting its fact node."))

(defgeneric ask (kb cluster pattern
                 &key include-inferred include-subtypes include-retracted include-tombstoned limit
                      clauses include-imports include-proofs do-backward-rules)
  (:documentation "Exhaustive fact retrieval; no truncation unless LIMIT. Optionally accepts multi-triple CLAUSES."))

(defgeneric ask-continuations (kb cluster goal continuation
                               &key include-inferred include-subtypes include-imports
                                    do-backward-rules include-retracted include-tombstoned)
  (:documentation "Continuation-passing multi-triple ?var query engine over working memory."))

(defgeneric query (kb cluster
                   &key clauses where select order-by limit offset count-only
                        include-inferred include-subtypes include-imports
                        include-proofs do-backward-rules include-tombstoned)
  (:documentation "Structured multi-triple ?var query over CLUSTER."))

(defgeneric define-rule (kb cluster name
                         &key direction importance body head enabled description
                              agent-id expected-version)
  (:documentation "Create or update a declarative cluster rule."))

(defgeneric list-rules (kb cluster &key direction enabled-only)
  (:documentation "List persisted declarative rules on CLUSTER."))

(defgeneric undefine-rule (kb cluster name &key agent-id expected-version)
  (:documentation "Remove declarative rule NAME from CLUSTER."))

(defgeneric delete-entity (kb cluster qid &key expected-version on-references agent-id reason)
  (:documentation "Soft-delete (tombstone) an entity, rejecting or atomically retracting live references."))

(defgeneric rename-entity (kb cluster old-slug new-slug &key expected-version agent-id)
  (:documentation "Atomically rename an entity and cascade QID updates across facts and alignments."))

(defgeneric update-type (kb cluster type-slug
                         &key expected-version parent-type parent-types meta-kind
                              expected-predicates remove-predicates predicates preview agent-id)
  (:documentation "Evolve a schema-card and its predicate definitions, with optional dry-run :preview."))

(defgeneric list-all (kb cluster type-slug &key include-subtypes only-incomplete include-tombstoned))

(defgeneric explain (kb cluster fact-id)
  (:documentation "→ the justification tree of FACT-ID."))

(defgeneric get-gaps (kb cluster &key target kinds))

(defgeneric get-frontier (kb cluster))

(defgeneric import-cluster (kb cluster-id snapshot &key if-exists format agent-id)
  (:documentation "Import or restore SNAPSHOT (a CLUSTER-SNAPSHOT, JSONL, Statice dump, or Joshua derivations) into CLUSTER-ID.
IF-EXISTS is :error or :replace. FORMAT is :jsonl (default), :statice-dump, or :joshua-derivations."))

(defgeneric derive-findings (kb cluster state)
  (:documentation "→ list of FINDING; each layer's rule pack contributes a method.")
  (:method-combination append :most-specific-last))

(defgeneric rule-packs (cluster)
  (:documentation "→ rule pack keywords loaded into CLUSTER's rule engine.")
  (:method-combination append :most-specific-last))

(defmethod rule-packs append ((cluster cluster))
  '(:baseline))

;;; Wire encoding

(defgeneric wire-form (object)
  (:documentation "→ jzon-ready JSON value. NIL encodes as [], :NULL as null, :FALSE as false,
other keywords as their kebab-case strings, records by their declared fields."))
