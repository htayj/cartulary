(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fact-antecedents inferred-fact-p frontier-stubs)))

;;; Cluster ids are accepted wherever a cluster record is: the gateway passes ids.

(defmethod tell ((kb knowledge-base) (cluster string) assertions
                 &rest arguments &key agent-id source-ref source-anchor-keys confidence on-conflict entities)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict entities))
  (apply #'tell kb (find-cluster kb cluster) assertions arguments))

(defmethod untell ((kb knowledge-base) (cluster string) fact-id &rest arguments &key agent-id reason)
  (declare (ignore agent-id reason))
  (apply #'untell kb (find-cluster kb cluster) fact-id arguments))

(defmethod ask ((kb knowledge-base) (cluster string) pattern
                &rest arguments &key include-inferred include-subtypes include-retracted limit)
  (declare (ignore include-inferred include-subtypes include-retracted limit))
  (apply #'ask kb (find-cluster kb cluster) pattern arguments))

(defmethod list-all ((kb knowledge-base) (cluster string) type-slug &rest arguments &key include-subtypes only-incomplete)
  (declare (ignore include-subtypes only-incomplete))
  (apply #'list-all kb (find-cluster kb cluster) type-slug arguments))

(defmethod explain ((kb knowledge-base) (cluster string) fact-id)
  (explain kb (find-cluster kb cluster) fact-id))

(defmethod get-gaps ((kb knowledge-base) (cluster string) &rest arguments &key target kinds)
  (declare (ignore target kinds))
  (apply #'get-gaps kb (find-cluster kb cluster) arguments))

(defmethod get-frontier ((kb knowledge-base) (cluster string))
  (get-frontier kb (find-cluster kb cluster)))

(defun current-state (kb cluster)
  (ensure-cluster-state kb (cluster-id cluster)))

(defmacro with-read-state ((state kb cluster) &body body)
  "Lazily memoized indexes and the JTMS are not thread-safe: reads hold the cluster lock too."
  (alexandria:once-only (kb cluster)
    `(with-cluster-lock (,kb (cluster-id ,cluster))
       (let ((,state (current-state ,kb ,cluster)))
         ,@body))))

;;; tell

(defgeneric fact-antecedents (kb cluster state)
  (:documentation "JTMS antecedents of every fact told into CLUSTER (Layer 3: its gate premises).")
  (:method (kb cluster state)
    (declare (ignore kb cluster state))
    '()))

(defmethod fact-antecedents (kb (cluster app-design-cluster) state)
  (declare (ignore kb state))
  (mapcar #'cartulary.jtms:gate-premise-id
          (remove-if-not (lambda (import-id) (cluster-id-revision import-id))
                         (cluster-imported-cluster-ids cluster))))

(defun anchor-ids-for-keys (wm keys)
  (mapcar (lambda (key)
            (let ((anchor (and (stringp key) (wm-anchor wm key))))
              (unless anchor
                (invalid "source_anchor_keys" "Anchor ~S is not registered in ~A." key (wm-cluster-id wm)))
              (source-anchor-id anchor)))
          keys))

(defun spec-entity (cluster-id spec meta-kind agent-id now &optional existing)
  (make-entity :cluster-id cluster-id :slug (entity-spec-slug spec)
               :canonical-name (or (entity-spec-canonical-name spec)
                                   (and existing (entity-canonical-name existing)))
               :aliases (sort (remove-duplicates (append (and existing (entity-aliases existing))
                                                         (entity-spec-aliases spec))
                                                 :test #'string=)
                              #'string<)
               :summary (or (entity-spec-summary spec) (and existing (entity-summary existing)))
               :type-slug (or (entity-spec-type spec) (and existing (entity-type-slug existing)))
               :meta-kind meta-kind
               :created-by (or (and existing (entity-created-by existing)) agent-id)
               :created-at (or (and existing (entity-created-at existing)) now)))

(defun entity-changed-p (old new)
  (not (string= (json-string (record->json old)) (json-string (record->json new)))))

(defun check-not-duplicate (state spec qid)
  (unless (entity-spec-force-new spec)
    (alexandria:when-let ((existing (first (remove qid (exact-matches state (list* (entity-spec-slug spec)
                                                                                   (entity-spec-canonical-name spec)
                                                                                   (entity-spec-aliases spec)))
                                                       :test #'string=))))
      (error 'duplicate-entity :field "entities" :existing-qid existing
                               :message (format nil "~A matches existing entity ~A; pass force_new to create it anyway."
                                                (entity-spec-slug spec) existing)))))

(defun possible-duplicates (kb cluster-id entities)
  "Fuzzy candidates for newly defined ENTITIES, excluding themselves."
  (alexandria:when-let ((resolver (kb-resolver kb)))
    (loop for entity in entities
          for query = (or (entity-canonical-name entity) (entity-slug entity))
          for candidates = (remove (entity-qid entity)
                                   (resolve-candidates resolver cluster-id query
                                                       :aliases (entity-aliases entity)
                                                       :type-slug (entity-type-slug entity) :limit 3)
                                   :key #'candidate-qid :test #'string=)
          when candidates
            collect (possible-duplicate-entry query candidates))))

(defun plan-entities (changeset state specs assertions agent-id now)
  "Add entity inserts/definitions and auto-stubs to CHANGESET.
→ (values created-qids defined-entities): DEFINED-ENTITIES are new or changed non-stub records."
  (let* ((wm (state-wm state))
         (cluster-id (wm-cluster-id wm))
         (created '())
         (defined '()))
    (dolist (spec specs)
      (let* ((qid (make-qid cluster-id (entity-spec-slug spec)))
             (existing (gethash qid (wm-entities wm)))
             (card (and (entity-spec-type spec) (wm-schema-card wm (entity-spec-type spec))))
             (meta-kind (cond (card (schema-card-meta-kind card))
                              (existing (entity-meta-kind existing))
                              (t :general))))
        (cond ((null existing)
               (check-not-duplicate state spec qid)
               (let ((entity (spec-entity cluster-id spec meta-kind agent-id now)))
                 (changeset-insert changeset entity)
                 (push qid created)
                 (push entity defined)))
              (t
               (let ((entity (spec-entity cluster-id spec meta-kind agent-id now existing)))
                 (when (entity-changed-p existing entity)
                   (changeset-update changeset :entity-define :qid qid :entity entity)
                   (push entity defined)))))))
    (dolist (qid (referenced-qids assertions))
      (when (and (own-qid-p wm qid)
                 (null (gethash qid (wm-entities wm)))
                 (not (member qid created :test #'string=)))
        (changeset-insert changeset (make-entity :cluster-id cluster-id :slug (qid-slug qid) :stub-p t
                                                 :created-by agent-id :created-at now))
        (push qid created)))
    (values (sort created #'string<) (nreverse defined))))

(defstruct (pending-fact (:constructor pending-fact (key id status &optional fact)) (:copier nil))
  key id status fact)

(defun plan-facts (changeset kb cluster state assertions &key agent-id source-ref anchor-ids confidence now)
  "Add facts, their justifications and dispute flips to CHANGESET. → fact ids, in assertion order.
An assertion identical to a live fact (or to an earlier one in the batch) reuses its id. A new
value for a single-valued predicate disputes itself and every active value it contradicts."
  (let* ((wm (state-wm state))
         (cluster-id (wm-cluster-id wm))
         (antecedents (fact-antecedents kb cluster state))
         (blocked (notevery (lambda (id) (cartulary.jtms:node-in-p (state-jtms state) id)) antecedents))
         (pending (make-hash-table :test 'equal))
         (disputed '())
         (fact-ids '()))
    (flet ((entries (subject predicate)
             (let ((key (cons subject predicate)))
               (multiple-value-bind (entries found) (gethash key pending)
                 (if found
                     entries
                     (setf (gethash key pending)
                           (mapcar (lambda (fact) (pending-fact (fact-object-key fact) (fact-id fact) (fact-status fact)))
                                   (wm-facts-about wm subject predicate)))))))
           (dispute (entry)
             (when (eq (pending-fact-status entry) :active)
               (setf (pending-fact-status entry) :disputed)
               (if (pending-fact-fact entry)
                   (setf (fact-status (pending-fact-fact entry)) :disputed)
                   (push (pending-fact-id entry) disputed)))))
      (dolist (assertion assertions)
        (let* ((subject (assertion-subject assertion))
               (predicate (assertion-predicate assertion))
               (key (object-ref-key (assertion-object assertion)))
               (entries (entries subject predicate))
               (same (find key entries :key #'pending-fact-key :test #'string=)))
          (if same
              (push (pending-fact-id same) fact-ids)
              (let* ((fact (make-instance 'fact :id (make-uuid-v7) :cluster-id cluster-id
                                                :subject subject :predicate predicate
                                                :object (assertion-object assertion)
                                                :status (if blocked :blocked :active)
                                                :asserted-by agent-id :source-ref source-ref
                                                :anchor-ids anchor-ids :confidence (or confidence 1)
                                                :created-at now))
                     (entry (pending-fact key (fact-id fact) (fact-status fact) fact)))
                (when (and entries (wm-single-valued-p wm predicate))
                  (mapc #'dispute (cons entry entries)))
                (changeset-insert changeset fact)
                (changeset-insert changeset (make-instance 'justification
                                                           :id (make-uuid-v7) :fact-id (fact-id fact)
                                                           :support :source :antecedents antecedents
                                                           :created-at now))
                (push (fact-id fact) fact-ids)
                (setf (gethash (cons subject predicate) pending) (append entries (list entry))))))))
    (dolist (id (sort disputed #'string<))
      (changeset-update changeset :fact-status :fact-id id :status :disputed))
    (nreverse fact-ids)))

(defun tell-event (cluster-id agent-id now fact-ids created source-ref)
  (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind :tell :actor agent-id :created-at now
                        :payload (json-object "fact_ids" (coerce (remove-duplicates fact-ids :test #'string=) 'vector)
                                              "created_entities" (coerce created 'vector)
                                              "source_ref" source-ref)))

(defmethod tell ((kb knowledge-base) (cluster cluster) assertions
                 &key agent-id source-ref source-anchor-keys confidence on-conflict entities)
  (declare (ignore on-conflict))
  (let* ((state (current-state kb cluster))
         (wm (state-wm state))
         (cluster-id (wm-cluster-id wm))
         (assertions (parse-assertions assertions cluster-id))
         (specs (parse-entity-specs entities))
         (anchor-keys (remove-duplicates (as-list source-anchor-keys) :test #'equal))
         (anchor-ids (anchor-ids-for-keys wm anchor-keys))
         (now (now-timestamp))
         (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                    :agent-id agent-id)))
    (multiple-value-bind (created defined) (plan-entities changeset state specs assertions agent-id now)
      (let* ((duplicates (possible-duplicates kb cluster-id
                                              (remove-if-not (lambda (entity)
                                                               (member (entity-qid entity) created :test #'string=))
                                                             defined)))
             (fact-ids (plan-facts changeset kb cluster state assertions
                                   :agent-id agent-id :source-ref source-ref :anchor-ids anchor-ids
                                   :confidence confidence :now now)))
        (dolist (key anchor-keys)
          (let ((anchor (wm-anchor wm key)))
            (when (and anchor (eq (source-anchor-coverage-status anchor) :uncataloged))
              (changeset-update changeset :anchor-coverage
                                :anchor-id (source-anchor-id anchor)
                                :status :cataloged))))
        (changeset-insert changeset (tell-event cluster-id agent-id now fact-ids created source-ref))
        (let ((new-state (commit-to-state kb state changeset)))
          (append (list :fact-ids fact-ids
                        :created-entities created
                        :cluster-version (state-version new-state))
                  (anti-neglect-envelope (state-findings new-state)
                                         :subjects (sort (remove-duplicates
                                                          (append (referenced-qids assertions)
                                                                  (mapcar #'entity-qid defined))
                                                          :test #'string=)
                                                         #'string<)
                                         :possible-duplicates duplicates)))))))

(defmethod tell :after ((kb knowledge-base) (cluster cluster) assertions
                       &key agent-id source-ref source-anchor-keys confidence on-conflict entities)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict))
  (alexandria:when-let ((resolver (kb-resolver kb)))
    (let* ((cluster-id (cluster-id cluster))
           (wm (state-wm (current-state kb cluster)))
           (qids (remove-duplicates
                  (append (mapcar (lambda (spec) (make-qid cluster-id (entity-spec-slug spec)))
                                  (parse-entity-specs entities))
                          (remove-if-not (lambda (qid) (own-qid-p wm qid))
                                         (referenced-qids (parse-assertions assertions cluster-id))))
                  :test #'string=))
           (records (remove nil (mapcar (lambda (qid) (gethash qid (wm-entities wm))) qids))))
      (when records
        (note-entities resolver (kb-backend kb) cluster-id records)))))

;;; untell

(defun settle-disputes (wm retracted-ids)
  "Facts left :disputed with a single remaining value once RETRACTED-IDS go OUT."
  (let ((settled '()))
    (dolist (id retracted-ids)
      (let ((fact (wm-fact wm id)))
        (when fact
          (let* ((remaining (remove-if (lambda (other) (member (fact-id other) retracted-ids :test #'string=))
                                       (wm-facts-about wm (fact-subject fact) (fact-predicate fact))))
                 (values (remove-duplicates (mapcar #'fact-object-key remaining) :test #'string=)))
            (when (<= (length values) 1)
              (dolist (other remaining)
                (when (eq (fact-status other) :disputed)
                  (pushnew (fact-id other) settled :test #'string=))))))))
    (sort settled #'string<)))

(defmethod untell ((kb knowledge-base) (cluster cluster) fact-id &key agent-id reason)
  (let* ((state (current-state kb cluster))
         (wm (state-wm state))
         (jtms (state-jtms state))
         (fact (or (wm-fact wm fact-id)
                   (error 'fact-not-found :id fact-id
                                          :message (format nil "Fact ~A is not in ~A." fact-id (cluster-id cluster))))))
    (when (eq (fact-status fact) :retracted)
      (invalid "fact_id" "Fact ~A is already retracted." fact-id))
    (let* ((now (now-timestamp))
           (cascaded (sort (copy-list (cartulary.jtms:retract-node jtms fact-id)) #'string<))
           (updates (cartulary.jtms:status-updates jtms :retracted-at now))
           (out-ids (loop for update in updates
                          when (member (getf update :status) '(:retracted :blocked))
                            collect (getf update :fact-id)))
           (changeset (make-changeset :cluster-id (cluster-id cluster) :expected-version (state-version state)
                                      :agent-id agent-id)))
      (dolist (update updates)
        (apply #'changeset-update changeset :fact-status update))
      (dolist (id (settle-disputes wm out-ids))
        (unless (find id updates :key (lambda (update) (getf update :fact-id)) :test #'string=)
          (changeset-update changeset :fact-status :fact-id id :status :active)))
      (changeset-insert changeset
                        (make-instance 'event :id (make-uuid-v7) :cluster-id (cluster-id cluster) :kind :untell
                                              :actor agent-id :created-at now
                                              :payload (json-object "fact_id" fact-id
                                                                    "cascaded" (coerce cascaded 'vector)
                                                                    "reason" reason)))
      (let ((new-state (commit-to-state kb state changeset)))
        (list :retracted fact-id :cascaded cascaded :cluster-version (state-version new-state))))))

;;; ask

(defun inferred-fact-p (wm fact)
  (or (equal (fact-asserted-by fact) "inferred:inverse")
      (some (lambda (justification) (member (justification-support justification) '(:rule :derivation)))
            (gethash (fact-id fact) (wm-justifications-by-fact wm)))))

(defun live-pattern-candidates (wm subject predicate object)
  "Live facts that can match via the narrowest working-memory index."
  (cond (subject (wm-facts-about wm subject predicate))
        ((and object (entity-object-p object)) (wm-facts-referencing wm (object-qid object)))
        (predicate (wm-facts-with-predicate wm predicate))
        (t (wm-live-facts wm))))

(defun live-entity-fact-exists-p (wm subject predicate object-qid)
  "True if WM already has a live fact (SUBJECT, PREDICATE, {:entity OBJECT-QID})."
  (some (lambda (fact) (equal object-qid (object-qid (fact-object fact))))
        (wm-facts-about wm subject predicate)))

(defun make-inferred-inverse-fact (source-fact inverse-predicate)
  "Synthesize a live inverse FACT for entity-valued SOURCE-FACT under INVERSE-PREDICATE."
  (let ((inv-subject (object-qid (fact-object source-fact)))
        (inv-object-qid (fact-subject source-fact)))
    (make-instance 'fact
                   :id (make-uuid-v5 (format nil "inverse:~A:~A" (fact-id source-fact) inverse-predicate))
                   :cluster-id (fact-cluster-id source-fact)
                   :subject inv-subject
                   :predicate inverse-predicate
                   :object (make-entity-object inv-object-qid)
                   :status :active
                   :asserted-by "inferred:inverse"
                   :source-ref (fact-source-ref source-fact)
                   :anchor-ids (fact-anchor-ids source-fact)
                   :confidence (fact-confidence source-fact)
                   :created-at (fact-created-at source-fact))))

(defun inverse-source-candidates (wm subject predicate object)
  "Live candidate source facts whose reversed entity-valued form can match (SUBJECT, PREDICATE, OBJECT).
Uses the narrowest working-memory index to avoid scanning all facts."
  (let ((target-subject (and object (object-qid object)))
        (source-predicates (and predicate (wm-predicate-inverses wm predicate))))
    (cond
      ((and object (not target-subject)) '())
      ((and predicate (null source-predicates)) '())
      ((zerop (hash-table-count (wm-inverse-predicates wm))) '())
      (target-subject
       (if source-predicates
           (loop for p in source-predicates
                 append (wm-facts-about wm target-subject p))
           (wm-facts-about wm target-subject)))
      (subject
       (wm-facts-referencing wm subject))
      (source-predicates
       (loop for p in source-predicates
             append (wm-facts-with-predicate wm p)))
      (t
       (loop for p being the hash-keys of (wm-inverse-predicates wm)
             append (wm-facts-with-predicate wm p))))))

(defun collect-inferred-inverse-facts (wm subject predicate object types)
  "Synthesize matching inferred inverse facts for an ASK pattern, deduplicated against live facts
and against each other."
  (let ((candidates (inverse-source-candidates wm subject predicate object)))
    (when candidates
      (let* ((target-subject (and object (object-qid object)))
             (matched
               (loop for source in candidates
                     for inv-subject = (object-qid (fact-object source))
                     for inverses = (and inv-subject (wm-predicate-inverses wm (fact-predicate source)))
                     when (and inverses
                               (or (null subject) (string= subject inv-subject))
                               (or (null target-subject) (string= target-subject (fact-subject source)))
                               (or (null predicate) (member predicate inverses :test #'string=))
                               (or (null types)
                                   (let ((entity (wm-entity wm inv-subject)))
                                     (and entity (member (entity-type-slug entity) types :test #'equal)))))
                       collect source)))
        (when matched
          (let ((seen (make-hash-table :test 'equal))
                (inferred '()))
            (dolist (source (sort matched #'string< :key #'fact-id))
              (let* ((inv-subject (object-qid (fact-object source)))
                     (inv-object-qid (fact-subject source))
                     (inverses (if predicate
                                   (list predicate)
                                   (wm-predicate-inverses wm (fact-predicate source)))))
                (dolist (inv-pred inverses)
                  (let ((key (list inv-subject inv-pred inv-object-qid)))
                    (unless (or (gethash key seen)
                                (live-entity-fact-exists-p wm inv-subject inv-pred inv-object-qid))
                      (setf (gethash key seen) t)
                      (push (make-inferred-inverse-fact source inv-pred) inferred))))))
            inferred))))))

(defmethod ask ((kb knowledge-base) (cluster cluster) pattern
                &key (include-inferred t) (include-subtypes t) include-retracted limit)
  (when limit
    (unless (and (integerp limit) (plusp limit))
      (invalid "limit" "~S is not a positive integer." limit)))
  (with-read-state (state kb cluster)
    (let ((wm (state-wm state))
          (pattern (parse-pattern pattern (cluster-id cluster))))
      (destructuring-bind (&key subject predicate object subject-type) pattern
        (let* ((types (and subject-type
                           (if include-subtypes (wm-type-descendants wm subject-type) (list subject-type))))
               (object-key (and object (object-ref-key object)))
               (facts '()))
          (flet ((matches-p (fact)
                   (and (or (null subject) (string= subject (fact-subject fact)))
                        (or (null predicate) (string= predicate (fact-predicate fact)))
                        (or (null object-key) (string= object-key (fact-object-key fact)))
                        (or (null types)
                            (let ((entity (wm-entity wm (fact-subject fact))))
                              (and entity (member (entity-type-slug entity) types :test #'equal))))
                        (or include-inferred (not (inferred-fact-p wm fact))))))
            (dolist (fact (live-pattern-candidates wm subject predicate object))
              (when (matches-p fact)
                (push fact facts)))
            (when include-inferred
              (dolist (fact (collect-inferred-inverse-facts wm subject predicate object types))
                (push fact facts)))
            (dolist (fact (wm-non-live-facts wm))
              (when (and (or include-retracted (not (eq (fact-status fact) :retracted)))
                         (matches-p fact))
                (push fact facts))))
          (let* ((sorted (sort facts (lambda (a b)
                                       (or (string< (fact-subject a) (fact-subject b))
                                           (and (string= (fact-subject a) (fact-subject b))
                                                (string< (fact-id a) (fact-id b)))))))
                 (total (length sorted)))
            (list :facts (if (and limit (< limit total)) (subseq sorted 0 limit) sorted)
                  :total total)))))))

;;; list-all

(defun missing-facets (wm entity)
  (let ((type (entity-type-slug entity)))
    (and type
         (remove-if (lambda (predicate)
                      (expected-facet-satisfied-p wm (entity-qid entity) predicate))
                    (wm-expected-predicates wm type)))))

(defmethod list-all ((kb knowledge-base) (cluster cluster) type-slug &key (include-subtypes t) only-incomplete)
  (with-read-state (state kb cluster)
    (let* ((wm (state-wm state))
          (type (check-slug type-slug :field "type"))
          (rows (loop for entity in (wm-entities-of-type wm type :include-subtypes include-subtypes)
                      for missing = (missing-facets wm entity)
                      when (or (not only-incomplete) missing)
                        collect (let ((json (record->json entity)))
                                  (setf (gethash "missing_facets" json) (coerce missing 'vector))
                                  json))))
      (list :entities rows :total (length rows)))))

;;; explain

(defmethod explain ((kb knowledge-base) (cluster cluster) fact-id)
  (with-read-state (state kb cluster)
    (let ((fact (or (wm-fact (state-wm state) (check-uuid fact-id :field "fact_id"))
                    (error 'fact-not-found :id fact-id
                                           :message (format nil "Fact ~A is not in ~A." fact-id (cluster-id cluster))))))
      (list :fact fact :tree (cartulary.jtms:explain-tree (state-jtms state) fact-id)))))

;;; get-gaps / get-frontier

(defmethod get-gaps ((kb knowledge-base) (cluster cluster) &key target kinds)
  (with-read-state (state kb cluster)
    (let* ((kinds (mapcar (lambda (kind) (as-vocab 'finding-kind kind "kinds")) (as-list kinds)))
          (findings (if target
                        (findings-for-target (state-wm state) (state-findings state) target :kinds kinds)
                        (filter-findings (state-findings state) :kinds kinds))))
      (list :findings findings :counts (finding-counts-json findings)))))

(defun frontier-stubs (findings)
  "get_frontier stub objects from FRONTIER-STUB findings; inferred_meta_kind only when known."
  (loop for finding in (findings-of-kind findings :frontier-stub)
        for detail = (finding-detail finding)
        collect (let ((stub (json-object "qid" (first (finding-subjects finding))
                                         "referenced_by" (gethash "referenced_by" detail))))
                  (unless (json-null-p (gethash "inferred_meta_kind" detail))
                    (setf (gethash "inferred_meta_kind" stub) (gethash "inferred_meta_kind" detail)))
                  stub)))

(defmethod get-frontier ((kb knowledge-base) (cluster cluster))
  (with-read-state (state kb cluster)
    (let ((stubs (frontier-stubs (state-findings state))))
      (list :stubs stubs :total (length stubs)))))
