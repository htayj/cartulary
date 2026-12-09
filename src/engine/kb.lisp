(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(knowledge-base make-kb kb-backend kb-resolver kb-max-retries kb-retry-count
            ensure-cluster-state refresh-cluster-state drop-cluster-state find-cluster
            with-cluster-lock
            assertion make-assertion assertion-subject assertion-predicate assertion-object
            parse-assertion parse-entity-spec parse-pattern
            list-clusters create-cluster define-type resolve-entity get-review-feed export-cluster-text
            attach-competency-packs *derivation-context*)))

;;; Knowledge base: backend + resolver + per-cluster state cache and locks (ACTION_PLAN §2.3)

(defclass knowledge-base ()
  ((backend :initarg :backend :reader kb-backend)
   (resolver :initarg :resolver :initform nil :reader kb-resolver)
   (max-retries :initarg :max-retries :initform 10 :reader kb-max-retries)
   (retry-count :initform 0 :accessor kb-retry-count)
   (states :initform (make-hash-table :test 'equal) :reader kb-states)
   (locks :initform (make-hash-table :test 'equal) :reader kb-locks)
   (lock :initform (bt:make-lock "cartulary-kb") :reader kb-lock))
  (:documentation "Engine entry point. Every operation on one cluster runs under that cluster's
recursive lock; cluster states are rebuilt after each commit and never persisted."))

(defun make-kb (&key backend resolver (max-retries 10))
  (unless (typep backend 'storage-backend)
    (error "MAKE-KB needs a STORAGE-BACKEND, not ~S." backend))
  (make-instance 'knowledge-base :backend backend :resolver resolver :max-retries max-retries))

(defun cluster-lock (kb cluster-id)
  (bt:with-lock-held ((kb-lock kb))
    (or (gethash cluster-id (kb-locks kb))
        (setf (gethash cluster-id (kb-locks kb))
              (bt:make-recursive-lock (format nil "cluster ~A" cluster-id))))))

(defmacro with-cluster-lock ((kb cluster-id) &body body)
  `(bt:with-recursive-lock-held ((cluster-lock ,kb ,cluster-id))
     ,@body))

(defmacro with-cluster-transaction ((kb cluster-id state &key (retry-on-stale t)) &body body)
  "Bind STATE to the current state of CLUSTER-ID and run BODY with lock and CAS retries."
  (alexandria:once-only (kb cluster-id)
    `(call-with-cluster-retries ,kb ,cluster-id
                                (lambda ()
                                  (let ((,state (ensure-cluster-state ,kb ,cluster-id)))
                                    ,@body))
                                :retry-on-stale ,retry-on-stale)))

(defun cached-state (kb cluster-id)
  (bt:with-lock-held ((kb-lock kb))
    (gethash cluster-id (kb-states kb))))

(defun install-state (kb state)
  "Cache STATE and drop cached states of clusters that import it (their imports are stale)."
  (let ((cluster-id (state-cluster-id state)))
    (bt:with-lock-held ((kb-lock kb))
      (loop for other being the hash-values of (kb-states kb)
            when (member cluster-id (cluster-imported-cluster-ids (state-cluster other)) :test #'string=)
              collect (state-cluster-id other) into dependents
            finally (dolist (dependent dependents) (remhash dependent (kb-states kb))))
      (setf (gethash cluster-id (kb-states kb)) state))))

(defun drop-cluster-state (kb cluster-id)
  (bt:with-lock-held ((kb-lock kb))
    (remhash cluster-id (kb-states kb))))

(defun import-snapshots (kb cluster)
  "Snapshots of CLUSTER's imports, from cache when loaded. Never takes another cluster's lock."
  (mapcar (lambda (import-id)
            (let ((state (cached-state kb import-id)))
              (if state
                  (state-snapshot state)
                  (load-cluster-snapshot (kb-backend kb) import-id))))
          (cluster-imported-cluster-ids cluster)))

(defun ensure-cluster-state (kb cluster-id)
  "The cached CLUSTER-STATE for CLUSTER-ID, loading it (and indexing it in the resolver) if needed."
  (or (cached-state kb cluster-id)
      (with-cluster-lock (kb cluster-id)
        (or (cached-state kb cluster-id)
            (let ((state (build-cluster-state kb (load-cluster-snapshot (kb-backend kb) cluster-id))))
              (alexandria:when-let ((resolver (kb-resolver kb)))
                (index-cluster resolver (kb-backend kb) (state-snapshot state)))
              (install-state kb state))))))

(defun refresh-cluster-state (kb cluster-id)
  "Reload CLUSTER-ID from the backend (after a lost compare-and-swap)."
  (drop-cluster-state kb cluster-id)
  (ensure-cluster-state kb cluster-id))

(defun find-cluster (kb cluster-id)
  "The current cluster record of CLUSTER-ID, an instance of its layer class."
  (state-cluster (ensure-cluster-state kb (check-cluster-id cluster-id))))

;;; Request parsing: wire JSON objects or Lisp plists

(defun input-get (input key &optional default)
  "Field KEY (a keyword) of a plist or a JSON object keyed by its snake_case name."
  (cond ((hash-table-p input)
         (multiple-value-bind (value present) (gethash (kebab->snake key) input)
           (if (and present (not (json-null-p value))) value default)))
        ((listp input) (getf input key default))
        (t (invalid (kebab->snake key) "~S is not an object." input))))

(defun input-present-p (input key)
  "True when KEY is explicitly present on plist or JSON object INPUT."
  (cond ((hash-table-p input) (nth-value 1 (gethash (kebab->snake key) input)))
        ((listp input) (not (null (get-properties input (list key)))))
        (t nil)))

(defun as-vocab (vocabulary value field)
  (if (stringp value)
      (parse-vocab vocabulary value :field field)
      (check-vocab vocabulary value :field field)))

(defun as-list (value)
  (if (and (vectorp value) (not (stringp value))) (coerce value 'list) value))

(defstruct (assertion (:constructor make-assertion (subject predicate object)) (:copier nil))
  (subject "" :type string)
  (predicate "" :type string)
  (object nil :type list))

(defun parse-object-ref (input cluster-id)
  (cond ((and (consp input) (eq (first input) :entity))
         (make-entity-object (resolve-ref (second input) cluster-id :field "object.entity")))
        ((and (consp input) (eq (first input) :literal))
         (make-literal-object (second input) (third input)))
        ((and (consp input) (eq (first input) :absent) (null (rest input)))
         (make-absent-object))
        ((hash-table-p input)
         (let ((keys (sort (alexandria:hash-table-keys input) #'string<)))
           (cond ((equal keys '("entity"))
                  (make-entity-object (resolve-ref (gethash "entity" input) cluster-id :field "object.entity")))
                 ((or (equal keys '("literal")) (equal keys '("datatype" "literal")))
                  (make-literal-object (gethash "literal" input)
                                       (alexandria:when-let ((datatype (input-get input :datatype)))
                                         (as-vocab 'literal-datatype datatype "object.datatype"))))
                 ((equal keys '("absent"))
                  (unless (eq (gethash "absent" input) t)
                    (invalid "object" "absent object ref requires absent to be true, not ~S." (gethash "absent" input)))
                  (make-absent-object))
                 (t (invalid "object" "An object is {entity}, {literal, datatype?}, or {absent: true}.")))))
        (t (invalid "object" "~S is not an object ref." input))))

(defun parse-assertion (input cluster-id)
  "An ASSERTION with refs resolved inside CLUSTER-ID."
  (if (assertion-p input)
      input
      (make-assertion (resolve-ref (input-get input :subject) cluster-id :field "subject")
                      (check-slug (input-get input :predicate) :field "predicate")
                      (parse-object-ref (input-get input :object) cluster-id))))

(defstruct (entity-spec (:copier nil))
  (slug "" :type string)
  (canonical-name nil)
  (aliases '() :type list)
  (type nil)
  (summary nil)
  (force-new nil))

(defun parse-entity-spec (input)
  (if (entity-spec-p input)
      input
      (make-entity-spec :slug (check-slug (input-get input :slug) :field "entities.slug")
                        :canonical-name (input-get input :canonical-name)
                        :aliases (as-list (input-get input :aliases))
                        :type (alexandria:when-let ((type (input-get input :type)))
                                (check-slug type :field "entities.type"))
                        :summary (input-get input :summary)
                        :force-new (input-get input :force-new))))

(defun parse-pattern (input cluster-id)
  "→ plist (:subject qid :predicate slug :object object-ref :subject-type slug), absent keys NIL."
  (let ((input (or input '())))
    (list :subject (alexandria:when-let ((ref (input-get input :subject)))
                     (resolve-ref ref cluster-id :field "pattern.subject"))
          :predicate (alexandria:when-let ((predicate (input-get input :predicate)))
                       (check-slug predicate :field "pattern.predicate"))
          :object (alexandria:when-let ((object (input-get input :object)))
                    (parse-object-ref object cluster-id))
          :subject-type (alexandria:when-let ((type (input-get input :subject-type)))
                          (check-slug type :field "pattern.subject_type")))))

;;; Baseline tool functions (gateway handlers are thin adapters over these)

(defvar *derivation-context* nil
  "Bound by apply-derivation (W4.1); TELL into a synthesis cluster requires it.")

(defun list-clusters (kb &key layer-kind)
  (list :clusters (list-cluster-records (kb-backend kb)
                                        :layer (and layer-kind (as-vocab 'layer-kind layer-kind "layer_kind")))))

(defgeneric attach-competency-packs (kb cluster changeset packs)
  (:documentation "Add unanswered cq-resolution rows for PACKS to CHANGESET. The catalog module specializes this.")
  (:method (kb cluster changeset packs)
    (declare (ignore kb cluster changeset))
    (when packs
      (invalid "cq_packs" "Competency packs are not available for this cluster."))))

(defun weights-alist (weights)
  (sort (if (hash-table-p weights)
            (loop for cluster-id being the hash-keys of weights using (hash-value weight)
                  collect (cons (check-cluster-id cluster-id :field "source_weights")
                                (if (json-null-p weight) nil weight)))
            (mapcar (lambda (pair) (cons (check-cluster-id (car pair) :field "source_weights") (cdr pair)))
                    weights))
        #'string< :key #'car))

(defun create-cluster (kb &key id description layer-kind prefix imports profile cq-packs
                            allow-draft-imports agent-id)
  "Create a cluster. A synthesis id without @rev becomes @rev1; imports must be ready
unless ALLOW-DRAFT-IMPORTS. → (:cluster cluster)."
  (let* ((layer-kind (as-vocab 'layer-kind layer-kind "layer_kind"))
         (id (check-cluster-id id :field "id"))
         (id (if (and (eq layer-kind :synthesis) (null (cluster-id-revision id)))
                 (cluster-id-at-revision id 1)
                 id))
         (imports (mapcar (lambda (import) (check-cluster-id import :field "imports")) (as-list imports)))
         (backend (kb-backend kb))
         (now (now-timestamp)))
    (dolist (import imports)
      (let ((imported (snapshot-cluster (load-cluster-snapshot backend import))))
        (unless (or allow-draft-imports (eq (cluster-gate-status imported) :ready))
          (error 'gate-not-ready :cluster-id import
                                 :message (format nil "Import ~A is not ready (~(~A~))."
                                                  import (cluster-gate-status imported))))))
    (let* ((cluster (make-cluster-instance :layer-kind layer-kind :id id :description description
                                           :prefix prefix :imported-cluster-ids imports
                                           :gate-status :draft :created-at now))
           (changeset (make-changeset :cluster-id id :expected-version 0 :agent-id agent-id
                                      :cluster-record cluster)))
      (when profile
        (unless (eq layer-kind :synthesis)
          (invalid "profile" "Only synthesis clusters carry a profile."))
        (changeset-insert changeset
                          (make-instance 'synthesis-profile
                                         :id (make-uuid-v7) :synth-cluster-id id
                                         :profile-name (input-get profile :name)
                                         :source-weights (weights-alist (input-get profile :source-weights))
                                         :design-axes (input-get profile :design-axes)
                                         :active-p t :created-at now)))
      (attach-competency-packs kb cluster changeset (as-list cq-packs))
      (changeset-insert changeset
                        (make-instance 'event :id (make-uuid-v7) :cluster-id id :kind :cluster-created
                                              :actor agent-id :created-at now
                                              :payload (json-object "layer_kind" (vocab-string layer-kind)
                                                                    "imports" (coerce imports 'vector)
                                                                    "allow_draft_imports"
                                                                    (and allow-draft-imports t)
                                                                    "cluster_version" 1)))
      (handler-case (commit-changeset backend changeset)
        (stale-cluster-version ()
          (invalid "id" "Cluster ~A already exists." id)))
      (list :cluster (state-cluster (refresh-cluster-state kb id))))))

(defun parse-predicate-spec (input)
  (let ((allowed (as-list (input-get input :allowed-values))))
    (unless (every #'stringp allowed)
      (invalid "allowed_values" "allowed_values must be strings."))
    (list :slug (check-slug (input-get input :slug) :field "expected_predicates.slug")
          :cardinality (as-vocab 'cardinality (input-get input :cardinality :multi) "cardinality")
          :value-kind (as-vocab 'value-kind (input-get input :value-kind :entity) "value_kind")
          :inverse (alexandria:when-let ((inverse (input-get input :inverse)))
                     (check-slug inverse :field "inverse"))
          :description (input-get input :description)
          :literal-datatype (alexandria:when-let ((dt (input-get input :literal-datatype)))
                              (as-vocab 'literal-datatype dt "literal_datatype"))
          :literal-datatype-present (input-present-p input :literal-datatype)
          :domain-types (mapcar (lambda (s) (check-slug s :field "domain_types"))
                                (as-list (input-get input :domain-types)))
          :domain-types-present (input-present-p input :domain-types)
          :range-types (mapcar (lambda (s) (check-slug s :field "range_types"))
                               (as-list (input-get input :range-types)))
          :range-types-present (input-present-p input :range-types)
          :allowed-values allowed
          :allowed-values-present (input-present-p input :allowed-values)
          :unique (and (input-get input :unique) t)
          :unique-present (input-present-p input :unique)
          :read-only (and (input-get input :read-only) t)
          :read-only-present (input-present-p input :read-only)
          :default-value (input-get input :default-value)
          :default-value-present (input-present-p input :default-value))))

(defun define-type (kb cluster-id type &key parent-type meta-kind expected-predicates agent-id expected-version)
  "Create or extend TYPE's schema card and the predicate definitions it expects.
→ (:type :inherited-expected :cluster-version)."
  (let ((type (check-slug type :field "type"))
        (parent-type (and parent-type (check-slug parent-type :field "parent_type")))
        (meta-kind (and meta-kind (as-vocab 'meta-kind meta-kind "meta_kind")))
        (specs (mapcar #'parse-predicate-spec (as-list expected-predicates))))
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (null expected-version))
      (check-revision-mutable kb (state-cluster state))
      (check-expected-version state expected-version)
      (let* ((wm (state-wm state))
             (existing (wm-schema-card wm type))
             (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                        :agent-id agent-id))
             (now (now-timestamp)))
        (dolist (spec specs)
          (let* ((definition (wm-predicate-def wm (getf spec :slug)))
                 (value-kind (getf spec :value-kind))
                 (inverse (or (getf spec :inverse)
                              (and definition (predicate-def-inverse-slug definition))))
                 (literal-datatype (if (getf spec :literal-datatype-present)
                                       (getf spec :literal-datatype)
                                       (and definition (predicate-def-literal-datatype definition)))))
            (when (and definition (not (eq (predicate-def-cardinality definition) (getf spec :cardinality))))
              (invalid "expected_predicates" "~A is already ~(~A~)-valued."
                       (getf spec :slug) (predicate-def-cardinality definition)))
            (when (and (eq value-kind :literal) inverse)
              (invalid "inverse" "Literal-valued predicate ~A cannot declare an inverse." (getf spec :slug)))
            (when (and (eq value-kind :entity) literal-datatype)
              (invalid "literal_datatype" "Entity-valued predicate ~A cannot declare a literal_datatype." (getf spec :slug)))
            (changeset-upsert changeset
                              (make-instance 'predicate-def
                                             :cluster-id cluster-id :slug (getf spec :slug)
                                             :cardinality (getf spec :cardinality)
                                             :value-kind value-kind
                                             :inverse-slug inverse
                                             :description (or (getf spec :description)
                                                              (and definition (predicate-def-description definition)))
                                             :literal-datatype literal-datatype
                                             :domain-types (if (getf spec :domain-types-present)
                                                               (getf spec :domain-types)
                                                               (and definition (predicate-def-domain-types definition)))
                                             :range-types (if (getf spec :range-types-present)
                                                              (getf spec :range-types)
                                                              (and definition (predicate-def-range-types definition)))
                                             :allowed-values (if (getf spec :allowed-values-present)
                                                                 (getf spec :allowed-values)
                                                                 (and definition (predicate-def-allowed-values definition)))
                                             :unique-p (if (getf spec :unique-present)
                                                           (getf spec :unique)
                                                           (and definition (predicate-def-unique-p definition)))
                                             :read-only-p (if (getf spec :read-only-present)
                                                              (getf spec :read-only)
                                                              (and definition (predicate-def-read-only-p definition)))
                                             :default-value (if (getf spec :default-value-present)
                                                                (getf spec :default-value)
                                                                (and definition (predicate-def-default-value definition)))))))
        (changeset-upsert changeset
                          (make-instance 'schema-card
                                         :cluster-id cluster-id :type-slug type
                                         :parent-type-slug (or parent-type (and existing (schema-card-parent-type-slug existing)))
                                         :meta-kind (or meta-kind (if existing (schema-card-meta-kind existing) :general))
                                         :expected-predicates
                                         (sort (remove-duplicates
                                                (append (and existing (schema-card-expected-predicates existing))
                                                        (mapcar (lambda (spec) (getf spec :slug)) specs))
                                                :test #'string=)
                                               #'string<)
                                         :updated-at now))
        (let ((new-state (commit-to-state kb state changeset)))
          (list :type type
                :inherited-expected (wm-expected-predicates (state-wm new-state) type)
                :cluster-version (state-version new-state)))))))

(defun resolve-entity (kb cluster-id name &key aliases type limit)
  "Exact normalized match first, then the resolver's ranked fuzzy candidates.
→ (:exact qid-or-:null :candidates :resolver :degraded)."
  (let ((limit (or limit 5))
        (aliases (as-list aliases)))
    (with-cluster-lock (kb cluster-id)
      (let* ((state (ensure-cluster-state kb cluster-id))
             (exact (exact-matches state (cons name aliases)))
             (resolver (kb-resolver kb)))
        (multiple-value-bind (candidates degraded)
            (if resolver
                (resolve-candidates resolver cluster-id name :aliases aliases :type-slug type :limit (+ limit (length exact)))
                (values '() t))
          (let ((fuzzy (remove-if (lambda (candidate)
                                    (member (candidate-qid candidate) exact :test #'string=))
                                  candidates)))
            (list :exact (or (first exact) :null)
                  :candidates (subseq fuzzy 0 (min limit (length fuzzy)))
                  :resolver (if resolver (resolver-name resolver) "lexical")
                  :degraded (if degraded t :false))))))))

(defun get-review-feed (kb &key since cluster limit)
  "→ (:events :next-since)."
  (let ((events (list-events (kb-backend kb) :since since
                                             :cluster-id (and cluster (check-cluster-id cluster))
                                             :limit (or limit 200))))
    (list :events events
          :next-since (or (and events (event-created-at (car (last events)))) :null))))

(defun export-cluster-text (kb cluster-id format &rest args
                            &key (include-justifications t) status encoding
                                 subgraph hops closed since-revision
                                 dedup-anchors justifications profile mode tms)
  (declare (ignore include-justifications status encoding subgraph hops closed
                   since-revision dedup-anchors justifications profile mode tms))
  (with-output-to-string (out)
    (apply #'export-cluster (kb-backend kb) (check-cluster-id cluster-id)
           (as-vocab 'export-format format "format") out args)))

;;; import_cluster (JSONL snapshot restore / clone)

(defun remap-import-uuid (id target-cluster-id)
  (when id
    (make-uuid-v5 (format nil "import:~A:~A" target-cluster-id id))))

(defun remap-import-detail (detail target-cluster-id anchor-id-set)
  (if (not (hash-table-p detail))
      (copy-field-tree detail)
      (let ((copy (copy-field-tree detail)))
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
         (source-id (cluster-id source-cluster))
         (same-id (string= source-id target-cluster-id)))
    (when same-id
      (let ((cluster (copy-state-record source-cluster)))
        (when (zerop (cluster-version cluster))
          (setf (cluster-version cluster) 1))
        (return-from retarget-snapshot-cluster
          (apply #'make-cluster-snapshot :cluster cluster
                 (loop for (nil . slot) in +snapshot-record-slots+
                       append (list (alexandria:make-keyword slot)
                                    (mapcar #'copy-state-record (slot-value snapshot slot))))))))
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
                       (t (list :literal (copy-field-tree (object-literal-value obj))
                                (object-literal-datatype obj))))))
        (let* ((cluster (make-cluster-instance
                         :layer-kind (cluster-layer-kind source-cluster)
                         :id target-cluster-id
                         :description (cluster-description source-cluster)
                         :prefix (cluster-prefix source-cluster)
                         :gate-status (cluster-gate-status source-cluster)
                         :version (max 1 (cluster-version source-cluster))
                         :parent-revision-id (cluster-parent-revision-id source-cluster)
                         :imported-cluster-ids (copy-list (cluster-imported-cluster-ids source-cluster))
                         :last-commit (ru (cluster-last-commit source-cluster))
                         :created-at (cluster-created-at source-cluster)))
               (entities
                 (mapcar (lambda (e)
                           (make-entity :cluster-id target-cluster-id
                                        :slug (entity-slug e)
                                        :canonical-name (entity-canonical-name e)
                                        :aliases (copy-list (entity-aliases e))
                                        :summary (entity-summary e)
                                        :type-slug (entity-type-slug e)
                                        :meta-kind (entity-meta-kind e)
                                        :stub-p (entity-stub-p e)
                                        :created-by (entity-created-by e)
                                        :created-at (entity-created-at e)))
                         (snapshot-entities snapshot)))
               (facts
                 (mapcar (lambda (f)
                           (make-instance 'fact
                                          :id (ru (fact-id f))
                                          :cluster-id target-cluster-id
                                          :subject (rq (fact-subject f))
                                          :predicate (fact-predicate f)
                                          :object (r-obj (fact-object f))
                                          :status (fact-status f)
                                          :asserted-by (fact-asserted-by f)
                                          :source-ref (fact-source-ref f)
                                          :anchor-ids (mapcar #'ru (fact-anchor-ids f))
                                          :confidence (fact-confidence f)
                                          :created-at (fact-created-at f)
                                          :retracted-at (fact-retracted-at f)
                                          :retraction-cause (ru (fact-retraction-cause f))))
                         (snapshot-facts snapshot)))
               (justifications
                 (mapcar (lambda (j)
                           (make-instance 'justification
                                          :id (ru (justification-id j))
                                          :fact-id (ru (justification-fact-id j))
                                          :support (justification-support j)
                                          :rule-name (justification-rule-name j)
                                          :antecedents (mapcar #'r-ant (justification-antecedents j))
                                          :out-antecedents (mapcar #'r-ant (justification-out-antecedents j))
                                          :detail (remap-import-detail (justification-detail j)
                                                                       target-cluster-id anchor-ids)
                                          :created-at (justification-created-at j)))
                         (snapshot-justifications snapshot)))
               (schema-cards
                 (mapcar (lambda (sc)
                           (make-instance 'schema-card
                                          :cluster-id target-cluster-id
                                          :type-slug (schema-card-type-slug sc)
                                          :parent-type-slug (schema-card-parent-type-slug sc)
                                          :meta-kind (schema-card-meta-kind sc)
                                          :expected-predicates (copy-list (schema-card-expected-predicates sc))
                                          :updated-at (schema-card-updated-at sc)))
                         (snapshot-schema-cards snapshot)))
               (predicate-defs
                 (mapcar (lambda (pd)
                           (make-instance 'predicate-def
                                          :cluster-id target-cluster-id
                                          :slug (predicate-def-slug pd)
                                          :cardinality (predicate-def-cardinality pd)
                                          :value-kind (predicate-def-value-kind pd)
                                          :inverse-slug (predicate-def-inverse-slug pd)
                                          :description (predicate-def-description pd)
                                          :literal-datatype (predicate-def-literal-datatype pd)
                                          :domain-types (copy-list (predicate-def-domain-types pd))
                                          :range-types (copy-list (predicate-def-range-types pd))
                                          :allowed-values (copy-list (predicate-def-allowed-values pd))
                                          :unique-p (predicate-def-unique-p pd)
                                          :read-only-p (predicate-def-read-only-p pd)
                                          :default-value (copy-field-tree (predicate-def-default-value pd))))
                         (snapshot-predicate-defs snapshot)))
               (anchors
                 (mapcar (lambda (a)
                           (make-instance 'source-anchor
                                          :id (ru (source-anchor-id a))
                                          :cluster-id target-cluster-id
                                          :anchor-key (source-anchor-anchor-key a)
                                          :kind (source-anchor-kind a)
                                          :locator (source-anchor-locator a)
                                          :title (source-anchor-title a)
                                          :coverage-status (source-anchor-coverage-status a)
                                          :scope-rationale (source-anchor-scope-rationale a)))
                         (snapshot-anchors snapshot)))
               (cq-resolutions
                 (mapcar (lambda (cq)
                           (make-instance 'cq-resolution
                                          :cluster-id target-cluster-id
                                          :cq-code (cq-resolution-cq-code cq)
                                          :status (cq-resolution-status cq)
                                          :supporting-fact-ids (mapcar #'ru (cq-resolution-supporting-fact-ids cq))
                                          :rationale (cq-resolution-rationale cq)
                                          :source-anchor-keys (copy-list (cq-resolution-source-anchor-keys cq))
                                          :updated-at (cq-resolution-updated-at cq)))
                         (snapshot-cq-resolutions snapshot)))
               (alignments
                 (mapcar (lambda (al)
                           (make-instance 'alignment
                                          :id (ru (alignment-id al))
                                          :synth-cluster-id target-cluster-id
                                          :left-qid (rq (alignment-left-qid al))
                                          :right-qid (rq (alignment-right-qid al))
                                          :alignment-rel (alignment-alignment-rel al)
                                          :distinguishing-invariant-qids
                                          (mapcar #'rq (alignment-distinguishing-invariant-qids al))
                                          :notes (alignment-notes al)
                                          :asserted-by (alignment-asserted-by al)
                                          :created-at (alignment-created-at al)))
                         (snapshot-alignments snapshot)))
               (profiles
                 (mapcar (lambda (pr)
                           (make-instance 'synthesis-profile
                                          :id (ru (synthesis-profile-id pr))
                                          :synth-cluster-id target-cluster-id
                                          :profile-name (synthesis-profile-profile-name pr)
                                          :source-weights (copy-field-tree (synthesis-profile-source-weights pr))
                                          :design-axes (copy-field-tree (synthesis-profile-design-axes pr))
                                          :active-p (synthesis-profile-active-p pr)
                                          :created-at (synthesis-profile-created-at pr)))
                         (snapshot-profiles snapshot)))
               (derivations
                 (mapcar (lambda (d)
                           (make-instance 'derivation
                                          :id (ru (derivation-id d))
                                          :lineage-id (ru (derivation-lineage-id d))
                                          :synth-cluster-id target-cluster-id
                                          :profile-id (ru (derivation-profile-id d))
                                          :operator (derivation-operator d)
                                          :source-qids (mapcar #'rq (derivation-source-qids d))
                                          :target-qids (mapcar #'rq (derivation-target-qids d))
                                          :dropped-invariant-qids (mapcar #'rq (derivation-dropped-invariant-qids d))
                                          :added-invariant-qids (mapcar #'rq (derivation-added-invariant-qids d))
                                          :by-qids (mapcar #'rq (derivation-by-qids d))
                                          :connects-qids (mapcar #'rq (derivation-connects-qids d))
                                          :until (derivation-until d)
                                          :drop-reason (derivation-drop-reason d)
                                          :rationale (derivation-rationale d)
                                          :jtms-fact-id (ru (derivation-jtms-fact-id d))
                                          :supersedes-id (ru (derivation-supersedes-id d))
                                          :status (derivation-status d)
                                          :created-by (derivation-created-by d)
                                          :created-at (derivation-created-at d)))
                         (snapshot-derivations snapshot)))
               (rules
                 (mapcar (lambda (r)
                           (make-instance 'rule
                                          :cluster-id target-cluster-id
                                          :name (rule-name r)
                                          :direction (rule-direction r)
                                          :importance (rule-importance r)
                                          :body (copy-field-tree (rule-body r))
                                          :head (copy-field-tree (rule-head r))
                                          :enabled-p (rule-enabled-p r)
                                          :description (rule-description r)
                                          :created-by (rule-created-by r)
                                          :created-at (rule-created-at r)))
                         (snapshot-rules snapshot))))
          (make-cluster-snapshot :cluster cluster
                                 :entities entities
                                 :facts facts
                                 :justifications justifications
                                 :schema-cards schema-cards
                                 :predicate-defs predicate-defs
                                 :anchors anchors
                                 :cq-resolutions cq-resolutions
                                 :alignments alignments
                                 :profiles profiles
                                 :derivations derivations
                                 :rules rules))))))

(defmethod import-cluster ((kb knowledge-base) cluster-id snapshot &key (if-exists :error) agent-id)
  (declare (ignore agent-id))
  (let* ((cluster-id (check-cluster-id cluster-id :field "cluster"))
         (policy (as-vocab 'import-if-exists (or if-exists :error) "if_exists"))
         (parsed (cond ((typep snapshot 'cluster-snapshot) snapshot)
                       ((or (stringp snapshot) (streamp snapshot))
                        (handler-case (jsonl->snapshot snapshot)
                          (com.inuoe.jzon:json-parse-error (e)
                            (invalid "jsonl" "Invalid JSONL snapshot: ~A" e))))
                       (t (invalid "jsonl" "Expected a CLUSTER-SNAPSHOT, JSONL string, or stream."))))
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
                                "rules" (length (snapshot-rules snap))))))))
