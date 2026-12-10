(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(fact-antecedents inferred-fact-p frontier-stubs)))

;;; Cluster ids are accepted wherever a cluster record is: the gateway passes ids.

(defmethod tell ((kb knowledge-base) (cluster string) assertions
                 &rest arguments &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version))
  (apply #'tell kb (find-cluster kb cluster) assertions arguments))

(defmethod untell ((kb knowledge-base) (cluster string) fact-id &rest arguments &key agent-id reason expected-version)
  (declare (ignore agent-id reason expected-version))
  (apply #'untell kb (find-cluster kb cluster) fact-id arguments))

(defmethod mutate ((kb knowledge-base) (cluster string)
                   &rest arguments &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict))
  (apply #'mutate kb (find-cluster kb cluster) arguments))

(defmethod unjustify ((kb knowledge-base) (cluster string) justification-id
                      &rest arguments &key expected-version agent-id reason)
  (declare (ignore expected-version agent-id reason))
  (apply #'unjustify kb (find-cluster kb cluster) justification-id arguments))

(defmethod ask ((kb knowledge-base) (cluster string) pattern
                &rest arguments &key include-inferred include-subtypes include-retracted include-tombstoned limit
                                     clauses include-imports include-proofs do-backward-rules)
  (declare (ignore include-inferred include-subtypes include-retracted include-tombstoned limit
                   clauses include-imports include-proofs do-backward-rules))
  (apply #'ask kb (find-cluster kb cluster) pattern arguments))

(defmethod list-all ((kb knowledge-base) (cluster string) type-slug
                     &rest arguments &key include-subtypes only-incomplete include-tombstoned)
  (declare (ignore include-subtypes only-incomplete include-tombstoned))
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
             (card (and (entity-spec-type spec)
                        (or (wm-schema-card wm (entity-spec-type spec))
                            (find-if (lambda (r)
                                       (and (typep r 'schema-card)
                                            (string= (schema-card-type-slug r) (entity-spec-type spec))))
                                     (changeset-upserts changeset)))))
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

(defun source-justification-detail (source-ref agent-id anchor-ids)
  (let ((detail (json-object)))
    (when source-ref (setf (gethash "source_ref" detail) source-ref))
    (when agent-id (setf (gethash "asserted_by" detail) agent-id))
    (when anchor-ids
      (setf (gethash "anchor_ids" detail)
            (coerce (sort (remove-duplicates (copy-list anchor-ids) :test #'string=) #'string<) 'vector)))
    detail))

(defun justification-provenance-covers-p (justification fact source-ref agent-id anchor-ids)
  "True when enabled :source JUSTIFICATION already covers (SOURCE-REF, AGENT-ID, ANCHOR-IDS)."
  (and (not (justification-disabled-p justification))
       (eq (justification-support justification) :source)
       (let* ((detail (justification-detail justification))
              (has-detail (hash-table-p detail))
              (j-source (if (and has-detail (nth-value 1 (gethash "source_ref" detail)))
                            (let ((v (gethash "source_ref" detail))) (unless (json-null-p v) v))
                            (and fact (fact-source-ref fact))))
              (j-actor (if (and has-detail (nth-value 1 (gethash "asserted_by" detail)))
                           (let ((v (gethash "asserted_by" detail))) (unless (json-null-p v) v))
                           (and fact (fact-asserted-by fact))))
              (j-anchors (if (and has-detail (nth-value 1 (gethash "anchor_ids" detail)))
                             (let ((v (gethash "anchor_ids" detail)))
                               (when (or (vectorp v) (listp v)) (coerce v 'list)))
                             (and fact (fact-anchor-ids fact)))))
         (and (equal source-ref j-source)
              (equal agent-id j-actor)
              (subsetp anchor-ids j-anchors :test #'string=)))))

(defun fact-provenance-covered-p (wm fact added-justifications source-ref agent-id anchor-ids)
  (let* ((fid (fact-id fact))
         (existing (gethash fid (wm-justifications-by-fact wm)))
         (added (gethash fid added-justifications)))
    (or (some (lambda (j) (justification-provenance-covers-p j fact source-ref agent-id anchor-ids))
              added)
        (some (lambda (j) (justification-provenance-covers-p j fact source-ref agent-id anchor-ids))
              existing)
        ;; Legacy fact with zero persisted justification records has an implicit premise on the fact itself.
        (and (null existing) (null added)
             (equal source-ref (fact-source-ref fact))
             (equal agent-id (fact-asserted-by fact))
             (subsetp anchor-ids (fact-anchor-ids fact) :test #'string=)))))

(defun find-restorable-unjustified-fact (wm jtms subject predicate object-key retracted-fact-ids)
  "Find a :retracted fact matching (SUBJECT, PREDICATE, OBJECT-KEY) that went OUT only because
all its justifications were disabled via unjustify (NOT permanently retracted via untell)."
  (first
   (sort (loop for fact in (wm-non-live-facts wm)
               for fid = (fact-id fact)
               when (and (eq (fact-status fact) :retracted)
                         (not (member fid retracted-fact-ids :test #'string=))
                         (string= (fact-subject fact) subject)
                         (string= (fact-predicate fact) predicate)
                         (string= (fact-object-key fact) object-key)
                         (not (cartulary.jtms:node-permanently-retracted-p jtms fid))
                         (let ((justs (gethash fid (wm-justifications-by-fact wm))))
                           (and justs (every #'justification-disabled-p justs))))
                 collect fact)
         #'string< :key #'fact-id)))

(defun plan-facts (changeset kb cluster state assertions
                   &key agent-id source-ref anchor-ids confidence now retracted-fact-ids)
  "Add facts, their justifications and dispute flips to CHANGESET. → fact ids, in assertion order.
An assertion identical to a live fact reuses its id and appends a new :source justification when
it brings distinct provenance (source-ref, asserted-by, or anchor-ids). An assertion matching an
unjustified (not permanently retracted) fact restores it cleanly. A new value for a single-valued
predicate disputes itself and every active value it contradicts (ignoring RETRACTED-FACT-IDS)."
  (let* ((wm (state-wm state))
         (jtms (state-jtms state))
         (cluster-id (wm-cluster-id wm))
         (antecedents (fact-antecedents kb cluster state))
         (blocked (notevery (lambda (id) (cartulary.jtms:node-in-p jtms id)) antecedents))
         (pending (make-hash-table :test 'equal))
         (added-justifications (make-hash-table :test 'equal))
         (restored-status (make-hash-table :test 'equal))
         (any-restored nil)
         (disputed '())
         (fact-ids '()))
    (flet ((entries (subject predicate)
             (let ((key (cons subject predicate)))
               (multiple-value-bind (entries found) (gethash key pending)
                 (if found
                     entries
                     (setf (gethash key pending)
                           (loop for fact in (wm-facts-about wm subject predicate)
                                 unless (member (fact-id fact) retracted-fact-ids :test #'string=)
                                   collect (pending-fact (fact-object-key fact) (fact-id fact) (fact-status fact))))))))
           (dispute (entry)
             (when (eq (pending-fact-status entry) :active)
               (setf (pending-fact-status entry) :disputed)
               (cond ((pending-fact-fact entry)
                      (setf (fact-status (pending-fact-fact entry)) :disputed))
                     ((nth-value 1 (gethash (pending-fact-id entry) restored-status))
                      (setf (gethash (pending-fact-id entry) restored-status) :disputed))
                     (t (pushnew (pending-fact-id entry) disputed :test #'string=))))))
      (dolist (assertion assertions)
        (let* ((subject (assertion-subject assertion))
               (predicate (assertion-predicate assertion))
               (key (object-ref-key (assertion-object assertion)))
               (entries (entries subject predicate))
               (same (find key entries :key #'pending-fact-key :test #'string=)))
          (if same
              (let* ((existing-id (pending-fact-id same))
                     (existing-fact (and (null (pending-fact-fact same)) (wm-fact wm existing-id))))
                (when (and existing-fact
                           (not (fact-provenance-covered-p wm existing-fact added-justifications
                                                           source-ref agent-id anchor-ids)))
                  (let ((extra (make-instance 'justification
                                              :id (make-uuid-v7) :fact-id existing-id
                                              :support :source :antecedents antecedents
                                              :detail (source-justification-detail source-ref agent-id anchor-ids)
                                              :created-at now)))
                    (changeset-insert changeset extra)
                    (push extra (gethash existing-id added-justifications))))
                (push existing-id fact-ids))
              (let ((restorable (find-restorable-unjustified-fact wm jtms subject predicate key retracted-fact-ids)))
                (if restorable
                    (let* ((restored-id (fact-id restorable))
                           (new-just (make-instance 'justification
                                                    :id (make-uuid-v7) :fact-id restored-id
                                                    :support :source :antecedents antecedents
                                                    :detail (source-justification-detail source-ref agent-id anchor-ids)
                                                    :created-at now))
                           (entry (pending-fact key restored-id (if blocked :blocked :active))))
                      (setf any-restored t)
                      (setf (gethash restored-id restored-status) (pending-fact-status entry))
                      (when (and entries (wm-single-valued-p wm predicate))
                        (mapc #'dispute (cons entry entries)))
                      (changeset-insert changeset new-just)
                      (push new-just (gethash restored-id added-justifications))
                      (cartulary.jtms:add-justification-record jtms new-just)
                      (push restored-id fact-ids)
                      (setf (gethash (cons subject predicate) pending) (append entries (list entry))))
                    (let* ((fact (make-instance 'fact :id (make-uuid-v7) :cluster-id cluster-id
                                                      :subject subject :predicate predicate
                                                      :object (assertion-object assertion)
                                                      :status (if blocked :blocked :active)
                                                      :asserted-by agent-id :source-ref source-ref
                                                      :anchor-ids anchor-ids :confidence (or confidence 1)
                                                      :created-at now))
                           (entry (pending-fact key (fact-id fact) (fact-status fact) fact))
                           (just (make-instance 'justification
                                                :id (make-uuid-v7) :fact-id (fact-id fact)
                                                :support :source :antecedents antecedents
                                                :detail (source-justification-detail source-ref agent-id anchor-ids)
                                                :created-at now)))
                      (when (and entries (wm-single-valued-p wm predicate))
                        (mapc #'dispute (cons entry entries)))
                      (changeset-insert changeset fact)
                      (changeset-insert changeset just)
                      (push just (gethash (fact-id fact) added-justifications))
                      (push (fact-id fact) fact-ids)
                      (setf (gethash (cons subject predicate) pending) (append entries (list entry))))))))))
    (when any-restored
      (cartulary.jtms:relabel jtms)
      (dolist (id (sort (alexandria:hash-table-keys restored-status) #'string<))
        (changeset-update changeset :fact-status :fact-id id :status (gethash id restored-status)))
      (dolist (update (cartulary.jtms:status-updates jtms :retracted-at now))
        (let ((id (getf update :fact-id)))
          (when (and (eq (getf update :status) :active)
                     (wm-persisted-fact-p wm id)
                     (not (nth-value 1 (gethash id restored-status)))
                     (not (member id retracted-fact-ids :test #'string=))
                     (not (member id disputed :test #'string=)))
            (changeset-update changeset :fact-status :fact-id id :status :active)))))
    (dolist (id (sort disputed #'string<))
      (changeset-update changeset :fact-status :fact-id id :status :disputed))
    (nreverse fact-ids)))

(defun tell-event (cluster-id agent-id now fact-ids created source-ref &optional cluster-version)
  (let ((payload (json-object "fact_ids" (coerce (remove-duplicates fact-ids :test #'string=) 'vector)
                              "created_entities" (coerce created 'vector)
                              "source_ref" source-ref)))
    (when cluster-version (setf (gethash "cluster_version" payload) cluster-version))
    (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind :tell :actor agent-id :created-at now
                          :payload payload)))

(defgeneric prepare-write-changeset (cluster changeset wm)
  (:documentation "Hook for cluster subclasses to fold prerequisite records (e.g. missing pillar definitions)
into a primary tell/mutate CHANGESET so writes stay atomic and CAS expected_version is preserved.")
  (:method ((cluster cluster) changeset wm)
    (declare (ignore changeset wm))
    nil))

(defmethod tell ((kb knowledge-base) (cluster cluster) assertions
                 &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore on-conflict expected-version))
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
    (prepare-write-changeset cluster changeset wm)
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
        (changeset-insert changeset (tell-event cluster-id agent-id now fact-ids created source-ref
                                                (1+ (state-version state))))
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
                       &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict expected-version))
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

(defun settle-disputes (wm retracted-ids &optional added-assertions)
  "Facts left :disputed with a single remaining value once RETRACTED-IDS go OUT (and ADDED-ASSERTIONS are added)."
  (let ((settled '()))
    (dolist (id retracted-ids)
      (let ((fact (wm-fact wm id)))
        (when fact
          (let* ((subject (fact-subject fact))
                 (predicate (fact-predicate fact))
                 (remaining (remove-if (lambda (other) (member (fact-id other) retracted-ids :test #'string=))
                                       (wm-facts-about wm subject predicate)))
                 (added-keys (loop for a in added-assertions
                                   when (and (string= (assertion-subject a) subject)
                                             (string= (assertion-predicate a) predicate))
                                     collect (object-ref-key (assertion-object a))))
                 (values (remove-duplicates (append (mapcar #'fact-object-key remaining) added-keys)
                                            :test #'string=)))
            (when (<= (length values) 1)
              (dolist (other remaining)
                (when (eq (fact-status other) :disputed)
                  (pushnew (fact-id other) settled :test #'string=))))))))
    (sort settled #'string<)))

(defmethod untell ((kb knowledge-base) (cluster cluster) fact-id &key agent-id reason expected-version)
  (declare (ignore expected-version))
  (let* ((state (current-state kb cluster))
         (wm (state-wm state))
         (jtms (state-jtms state))
         (fact (or (wm-fact wm fact-id)
                   (error 'fact-not-found :id fact-id
                                          :message (format nil "Fact ~A is not in ~A." fact-id (cluster-id cluster))))))
    (when (wm-derived-fact-p wm fact-id)
      (invalid "fact_id" "Fact ~A is derived by a forward rule; retract one of its premise antecedents instead." fact-id))
    (when (eq (fact-status fact) :retracted)
      (invalid "fact_id" "Fact ~A is already retracted." fact-id))
    (let* ((now (now-timestamp))
           (cascaded (sort (copy-list (cartulary.jtms:retract-node jtms fact-id)) #'string<))
           (updates (remove-if-not (lambda (u) (wm-persisted-fact-p wm (getf u :fact-id)))
                                   (cartulary.jtms:status-updates jtms :retracted-at now)))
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
                                                                    "reason" reason
                                                                    "cluster_version" (1+ (state-version state)))))
      (let ((new-state (commit-to-state kb state changeset)))
        (list :retracted fact-id :cascaded cascaded :cluster-version (state-version new-state))))))

;;; mutate

(defun mutate-event (cluster-id agent-id now retracted cascaded fact-ids created updated source-ref
                     &optional cluster-version)
  (let ((kind (cond (fact-ids :tell)
                    (retracted :untell)
                    (t :entity-defined)))
        (payload (json-object "action" "mutate"
                              "retracted" (coerce retracted 'vector)
                              "cascaded" (coerce cascaded 'vector)
                              "fact_ids" (coerce (remove-duplicates fact-ids :test #'string=) 'vector)
                              "created_entities" (coerce created 'vector)
                              "updated_entities" (coerce updated 'vector))))
    (when source-ref (setf (gethash "source_ref" payload) source-ref))
    (when cluster-version (setf (gethash "cluster_version" payload) cluster-version))
    (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind kind
                          :actor agent-id :created-at now :payload payload)))

(defmethod mutate ((kb knowledge-base) (cluster cluster)
                   &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore expected-version on-conflict))
  (let* ((state (current-state kb cluster))
         (wm (state-wm state))
         (jtms (state-jtms state))
         (cluster-id (wm-cluster-id wm))
         (untell-specs (parse-untell-specs untells))
         (specs (parse-entity-specs entities))
         (assertions (parse-optional-assertions facts cluster-id))
         (delete-specs (parse-delete-specs deletes cluster-id))
         (anchor-keys (remove-duplicates (as-list source-anchor-keys) :test #'equal))
         (anchor-ids (anchor-ids-for-keys wm anchor-keys))
         (now (now-timestamp))
         (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                    :agent-id agent-id))
         (direct-retracted (mapcar #'untell-spec-fact-id untell-specs))
         (delete-retracted '())
         (deleted-qids (mapcar #'delete-spec-qid delete-specs))
         (out-ids '())
         (cascaded '())
         (retract-updates '()))
    (prepare-write-changeset cluster changeset wm)
    (dolist (dspec delete-specs)
      (when (eq (delete-spec-on-references dspec) :retract)
        (let ((dqid (delete-spec-qid dspec)))
          (dolist (f (append (wm-facts-about wm dqid) (wm-facts-referencing wm dqid)))
            (let ((fid (fact-id f)))
              (when (and (wm-persisted-fact-p wm fid)
                         (not (member fid direct-retracted :test #'string=)))
                (pushnew fid delete-retracted :test #'string=)))))))
    (let ((all-direct-retracted (append direct-retracted (sort delete-retracted #'string<))))
      (when all-direct-retracted
        (dolist (fid all-direct-retracted)
          (cartulary.jtms:retract-node jtms fid))
        (let ((all-updates (cartulary.jtms:status-updates jtms :retracted-at now)))
          (setf retract-updates (remove-if-not (lambda (u) (wm-persisted-fact-p wm (getf u :fact-id))) all-updates)
                out-ids (loop for update in all-updates
                              when (member (getf update :status) '(:retracted :blocked))
                                collect (getf update :fact-id))
                cascaded (sort (set-difference (copy-list out-ids) all-direct-retracted :test #'string=) #'string<))
          (dolist (update retract-updates)
            (apply #'changeset-update changeset :fact-status update))))
      (multiple-value-bind (created defined) (plan-entities changeset state specs assertions agent-id now)
        (let* ((updated (sort (remove-if (lambda (qid) (member qid created :test #'string=))
                                         (mapcar #'entity-qid defined))
                              #'string<))
               (duplicates (possible-duplicates kb cluster-id
                                                (remove-if-not (lambda (entity)
                                                                 (member (entity-qid entity) created :test #'string=))
                                                               defined)))
               (fact-ids (when assertions
                           (plan-facts changeset kb cluster state assertions
                                       :agent-id agent-id :source-ref source-ref :anchor-ids anchor-ids
                                       :now now :retracted-fact-ids out-ids)))
               (already-updated (loop for (op . args) in (changeset-updates changeset)
                                      when (eq op :fact-status) collect (getf args :fact-id))))
          (dolist (id (settle-disputes wm out-ids assertions))
            (unless (member id already-updated :test #'string=)
              (changeset-update changeset :fact-status :fact-id id :status :active)))
          (dolist (dqid deleted-qids)
            (changeset-update changeset :entity-tombstone :qid dqid :tombstoned t))
          (dolist (key anchor-keys)
            (let ((anchor (wm-anchor wm key)))
              (when (and anchor (eq (source-anchor-coverage-status anchor) :uncataloged))
                (changeset-update changeset :anchor-coverage
                                  :anchor-id (source-anchor-id anchor)
                                  :status :cataloged))))
          (changeset-insert changeset
                            (mutate-event cluster-id agent-id now all-direct-retracted cascaded
                                          fact-ids created updated source-ref
                                          (1+ (state-version state))))
          (let* ((new-state (commit-to-state kb state changeset))
                 (retracted-subjects (loop for fid in all-direct-retracted
                                           for f = (wm-fact wm fid)
                                           when f collect (fact-subject f)))
                 (subjects (sort (remove-duplicates
                                  (append (referenced-qids assertions)
                                          (mapcar #'entity-qid defined)
                                          retracted-subjects)
                                  :test #'string=)
                                 #'string<)))
            (append (list :retracted all-direct-retracted
                          :cascaded cascaded
                          :fact-ids fact-ids
                          :created-entities created
                          :updated-entities updated
                          :cluster-version (state-version new-state))
                    (when deleted-qids (list :deleted-entities deleted-qids))
                    (anti-neglect-envelope (state-findings new-state)
                                           :subjects subjects
                                           :possible-duplicates duplicates))))))))

(defmethod mutate :after ((kb knowledge-base) (cluster cluster)
                          &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore expected-version agent-id source-ref source-anchor-keys untells on-conflict))
  (alexandria:when-let ((resolver (kb-resolver kb)))
    (let* ((cluster-id (cluster-id cluster))
           (state (current-state kb cluster)))
      (if deletes
          (index-cluster resolver (kb-backend kb) (state-snapshot state))
          (let* ((wm (state-wm state))
                 (qids (remove-duplicates
                        (append (mapcar (lambda (spec) (make-qid cluster-id (entity-spec-slug spec)))
                                        (parse-entity-specs entities))
                                (remove-if-not (lambda (qid) (own-qid-p wm qid))
                                               (referenced-qids (parse-optional-assertions facts cluster-id))))
                        :test #'string=))
                 (records (remove nil (mapcar (lambda (qid) (gethash qid (wm-entities wm))) qids))))
            (when records
              (note-entities resolver (kb-backend kb) cluster-id records)))))))

;;; unjustify

(defmethod unjustify ((kb knowledge-base) (cluster cluster) justification-id
                      &key expected-version agent-id reason)
  (declare (ignore expected-version))
  (let* ((state (current-state kb cluster))
         (wm (state-wm state))
         (jtms (state-jtms state))
         (cluster-id (cluster-id cluster))
         (justification (or (wm-justification wm justification-id)
                            (error 'not-found :kind "justification" :id justification-id
                                              :message (format nil "Justification ~A is not in ~A."
                                                               justification-id cluster-id)))))
    (when (justification-disabled-p justification)
      (invalid "justification_id" "Justification ~A is already disabled." justification-id))
    (let* ((now (now-timestamp))
           (fact-id (justification-fact-id justification))
           (detail (let ((copy (if (hash-table-p (justification-detail justification))
                                   (copy-field-tree (justification-detail justification))
                                   (json-object))))
                     (setf (gethash "disabled" copy) t
                           (gethash "disabled_reason" copy) reason
                           (gethash "disabled_by" copy) (or agent-id 'null)
                           (gethash "disabled_at" copy) now)
                     copy)))
      (cartulary.jtms:disable-justification jtms justification-id)
      (let* ((all-updates (cartulary.jtms:status-updates jtms :retracted-at now))
             (updates (remove-if-not (lambda (u) (wm-persisted-fact-p wm (getf u :fact-id))) all-updates))
             (out-ids (sort (loop for update in all-updates
                                  when (member (getf update :status) '(:retracted :blocked))
                                    collect (getf update :fact-id))
                            #'string<))
             (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                        :agent-id agent-id)))
        (changeset-update changeset :justification-detail
                          :justification-id justification-id :detail detail)
        (dolist (update updates)
          (apply #'changeset-update changeset :fact-status update))
        (dolist (id (settle-disputes wm out-ids))
          (unless (find id updates :key (lambda (update) (getf update :fact-id)) :test #'string=)
            (changeset-update changeset :fact-status :fact-id id :status :active)))
        (changeset-insert changeset
                          (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind :untell
                                                :actor agent-id :created-at now
                                                :payload (json-object "action" "unjustify"
                                                                      "fact_id" fact-id
                                                                      "justification_id" justification-id
                                                                      "retracted_facts" (coerce out-ids 'vector)
                                                                      "reason" reason
                                                                      "cluster_version" (1+ (state-version state)))))
        (let* ((new-state (commit-to-state kb state changeset))
               (new-wm (state-wm new-state))
               (updated-fact (wm-fact new-wm fact-id))
               (remaining (count-if-not #'justification-disabled-p
                                        (gethash fact-id (wm-justifications-by-fact new-wm)))))
          (list :fact-id fact-id
                :justification-id justification-id
                :fact-status (fact-status updated-fact)
                :retracted-facts out-ids
                :remaining-justifications remaining
                :cluster-version (state-version new-state)))))))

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

(defun collect-backward-pattern-facts (wm cluster-id subject predicate object subject-type
                                       &key (include-subtypes t) (include-imports nil))
  "Synthesize derived FACT records from enabled :backward rules matching a single-triple ASK pattern.
Returns (values facts proof-table)."
  (when (zerop (hash-table-count (wm-backward-rules-by-predicate wm)))
    (return-from collect-backward-pattern-facts (values nil nil)))
  (let* ((ctx (make-query-context wm
                                  :include-inferred t
                                  :include-subtypes include-subtypes
                                  :include-imports include-imports
                                  :do-backward-rules t
                                  :collect-proofs t))
         (subj-term (or subject '(:var "?_s")))
         (pred-term (or predicate '(:var "?_p")))
         (obj-term (cond ((null object) '(:var "?_o"))
                         ((entity-object-p object) (list :entity-const (object-qid object)))
                         ((absent-object-p object) (list :absent-const))
                         (t (list :literal-const (object-literal-value object)))))
         (seen (make-hash-table :test 'equal))
         (facts '())
         (proofs (make-hash-table :test 'equal)))
    (eval-backward-rules
     ctx subj-term pred-term obj-term subject-type '() '()
     (lambda (new-env new-proof derived-triple)
       (declare (ignore new-env))
       (destructuring-bind (hs hp ho-ref) derived-triple
         (let* ((okey (object-ref-key ho-ref))
                (tkey (list hs hp okey)))
           (unless (or (gethash tkey seen)
                       (some (lambda (f) (string= okey (fact-object-key f)))
                             (wm-facts-about wm hs hp)))
             (setf (gethash tkey seen) t)
             (let* ((rule-name (if (and new-proof (eq (first (first new-proof)) :backward-rule))
                                   (second (first new-proof))
                                   "backward-rule"))
                    (fid (make-uuid-v5 (format nil "backward:~A:~A:~A:~A" cluster-id hs hp okey)))
                    (fact (make-instance 'fact
                                         :id fid
                                         :cluster-id cluster-id
                                         :subject hs
                                         :predicate hp
                                         :object ho-ref
                                         :status :active
                                         :asserted-by (format nil "rule:~A" rule-name)
                                         :source-ref (format nil "rule:~A" rule-name)
                                         :confidence 1)))
               (push fact facts)
               (setf (gethash fid proofs) (proof->json new-proof))))))))
    (values facts proofs)))

(defmethod ask ((kb knowledge-base) (cluster cluster) pattern
                &key (include-inferred t) (include-subtypes t) include-retracted include-tombstoned limit
                     clauses include-imports include-proofs (do-backward-rules t))
  (when limit
    (unless (and (integerp limit) (plusp limit))
      (invalid "limit" "~S is not a positive integer." limit)))
  ;; Multi-triple ?var query path when CLAUSES is supplied to ask
  (when clauses
    (let* ((cluster-id (cluster-id cluster))
           (compiled (parse-clause-list clauses cluster-id))
           (goal (if (= 1 (length compiled)) (first compiled) (list :and compiled)))
           (select-vars (collect-clause-vars goal)))
      (with-read-state (state kb cluster)
        (let* ((wm (state-wm state))
               (ctx (make-query-context wm
                                        :include-inferred include-inferred
                                        :include-subtypes include-subtypes
                                        :include-imports include-imports
                                        :include-retracted include-retracted
                                        :include-tombstoned include-tombstoned
                                        :do-backward-rules do-backward-rules
                                        :collect-proofs t))
               (seen-rows (make-hash-table :test 'equal))
               (rows '())
               (fact-table (make-hash-table :test 'equal)))
          (eval-clause ctx goal '() '()
                       (lambda (env proof)
                         (let* ((projected (project-env-json env select-vars))
                                (key (json-string projected)))
                           (proof-collect-facts proof fact-table)
                           (unless (gethash key seen-rows)
                             (setf (gethash key seen-rows) t)
                             (push (list env key proof projected) rows)))))
          (let* ((sorted (sort rows (lambda (a b) (string< (second a) (second b)))))
                 (total (length sorted))
                 (sliced (if (and limit (< limit total)) (subseq sorted 0 limit) sorted))
                 (bindings (mapcar (lambda (r)
                                     (let ((obj (fourth r)))
                                       (when include-proofs
                                         (setf (gethash "_proof" obj) (proof->json (third r))))
                                       obj))
                                   sliced))
                 (facts (sort (alexandria:hash-table-values fact-table)
                              (lambda (a b)
                                (or (string< (fact-subject a) (fact-subject b))
                                    (and (string= (fact-subject a) (fact-subject b))
                                         (string< (fact-id a) (fact-id b))))))))
            (return-from ask
              (list :facts facts
                    :bindings bindings
                    :total total)))))))
  ;; Classic single-triple ask path (100% backwards-compatible, now supporting backward rules, imports, proofs)
  (with-read-state (state kb cluster)
    (let* ((wm (state-wm state))
           (wms (if include-imports (cons wm (wm-imported-indexes wm)) (list wm)))
           (pattern (parse-pattern pattern (cluster-id cluster))))
      (destructuring-bind (&key subject predicate object subject-type) pattern
        (let* ((types (and subject-type
                           (if include-subtypes
                               (remove-duplicates
                                (loop for w in wms append (wm-type-descendants w subject-type))
                                :test #'string=)
                               (list subject-type))))
               (object-key (and object (object-ref-key object)))
               (facts '())
               (seen-ids (make-hash-table :test 'equal))
               (proofs (when include-proofs (make-hash-table :test 'equal))))
          (flet ((entity-in-wms (qid)
                   (or (wm-entity wm qid)
                       (loop for w in (rest wms) for e = (gethash qid (wm-entities w)) when e return e)))
                 (note-fact (fact)
                   (unless (gethash (fact-id fact) seen-ids)
                     (setf (gethash (fact-id fact) seen-ids) t)
                     (push fact facts))))
            (flet ((entity-visible-p (qid)
                     (or include-tombstoned
                         (let ((entity (entity-in-wms qid)))
                           (or (null entity) (not (entity-tombstoned-p entity)))))))
              (flet ((fact-visible-p (fact)
                       (and (entity-visible-p (fact-subject fact))
                            (or (not (entity-object-p (fact-object fact)))
                                (entity-visible-p (object-qid (fact-object fact))))))
                     (matches-p (w fact)
                       (and (or (null subject) (string= subject (fact-subject fact)))
                            (or (null predicate) (string= predicate (fact-predicate fact)))
                            (or (null object-key) (string= object-key (fact-object-key fact)))
                            (or (null types)
                                (let ((entity (entity-in-wms (fact-subject fact))))
                                  (and entity (member (entity-type-slug entity) types :test #'equal))))
                            (or include-inferred (not (inferred-fact-p w fact))))))
                (dolist (w wms)
                  (dolist (fact (live-pattern-candidates w subject predicate object))
                    (when (and (fact-visible-p fact) (matches-p w fact))
                      (note-fact fact)
                      (when proofs
                        (setf (gethash (fact-id fact) proofs)
                              (proof->json (list (list :fact fact)))))))
                  (when include-inferred
                    (dolist (fact (collect-inferred-inverse-facts w subject predicate object types))
                      (when (fact-visible-p fact)
                        (note-fact fact)
                        (when proofs
                          (setf (gethash (fact-id fact) proofs)
                                (json-object "fact_ids" (vector (fact-id fact))
                                             "steps" (vector (json-object "kind" "inverse"
                                                                          "fact_id" (fact-id fact)
                                                                          "rule" "inverse-predicate"))))))))
                  (dolist (fact (wm-non-live-facts w))
                    (when (and (fact-visible-p fact)
                               (or include-retracted (not (eq (fact-status fact) :retracted)))
                               (matches-p w fact))
                      (note-fact fact))))
                (when (and include-inferred do-backward-rules)
                  (multiple-value-bind (bw-facts bw-proofs)
                      (collect-backward-pattern-facts wm (cluster-id cluster) subject predicate object subject-type
                                                      :include-subtypes include-subtypes
                                                      :include-imports include-imports)
                    (dolist (bf bw-facts)
                      (when (fact-visible-p bf)
                        (note-fact bf)
                        (when (and proofs bw-proofs)
                          (setf (gethash (fact-id bf) proofs) (gethash (fact-id bf) bw-proofs))))))))))
          (let* ((sorted (sort facts (lambda (a b)
                                       (or (string< (fact-subject a) (fact-subject b))
                                           (and (string= (fact-subject a) (fact-subject b))
                                                (string< (fact-id a) (fact-id b)))))))
                 (total (length sorted))
                 (sliced (if (and limit (< limit total)) (subseq sorted 0 limit) sorted)))
            (if include-proofs
                (list :facts sliced :total total :proofs proofs)
                (list :facts sliced :total total))))))))

;;; list-all

(defun missing-facets (wm entity)
  (let ((type (entity-type-slug entity)))
    (and type
         (remove-if (lambda (predicate)
                      (expected-facet-satisfied-p wm (entity-qid entity) predicate))
                    (wm-expected-predicates wm type)))))

(defmethod list-all ((kb knowledge-base) (cluster cluster) type-slug
                     &key (include-subtypes t) only-incomplete include-tombstoned)
  (with-read-state (state kb cluster)
    (let* ((wm (state-wm state))
           (type (check-slug type-slug :field "type"))
           (rows (loop for entity in (wm-entities-of-type wm type
                                                          :include-subtypes include-subtypes
                                                          :include-tombstoned include-tombstoned)
                       for missing = (missing-facets wm entity)
                       when (or (not only-incomplete) missing)
                         collect (let ((json (record->json entity)))
                                   (setf (gethash "missing_facets" json) (coerce missing 'vector))
                                   json))))
      (list :entities rows :total (length rows)))))

;;; explain

(defun find-inferred-inverse-fact (wm fact-id)
  "When FACT-ID matches a live ephemeral inferred:inverse fact, return (values inverse-fact source-fact)."
  (when (plusp (hash-table-count (wm-inverse-predicates wm)))
    (loop for pred being the hash-keys of (wm-inverse-predicates wm)
            using (hash-value inverses)
          do (dolist (source (wm-facts-with-predicate wm pred))
               (alexandria:when-let ((inv-subject (object-qid (fact-object source))))
                 (dolist (inv-pred inverses)
                   (let ((candidate-id (make-uuid-v5 (format nil "inverse:~A:~A" (fact-id source) inv-pred))))
                     (when (and (string= candidate-id fact-id)
                                (not (live-entity-fact-exists-p wm inv-subject inv-pred (fact-subject source))))
                       (return-from find-inferred-inverse-fact
                         (values (make-inferred-inverse-fact source inv-pred) source))))))))))

(defmethod explain ((kb knowledge-base) (cluster cluster) fact-id)
  (with-read-state (state kb cluster)
    (let* ((wm (state-wm state))
           (jtms (state-jtms state))
           (fid (check-uuid fact-id :field "fact_id"))
           (fact (wm-fact wm fid)))
      (if fact
          (let ((nogoods (fact-nogoods wm jtms fid)))
            (if nogoods
                (list :fact fact
                      :tree (cartulary.jtms:explain-tree jtms fid)
                      :nogoods nogoods)
                (list :fact fact
                      :tree (cartulary.jtms:explain-tree jtms fid))))
          (multiple-value-bind (inv-fact source-fact) (find-inferred-inverse-fact wm fid)
            (unless inv-fact
              (error 'fact-not-found :id fid
                                     :message (format nil "Fact ~A is not in ~A." fid (cluster-id cluster))))
            (list :fact inv-fact
                  :tree (json-object
                         "fact_id" (fact-id inv-fact)
                         "status" (vocab-string (fact-status inv-fact))
                         "label" "in"
                         "support" "rule"
                         "mnemonic" "inverse-predicate"
                         "rule" "inverse-predicate"
                         "source" (or (fact-source-ref inv-fact) 'null)
                         "antecedents" (vector (cartulary.jtms:explain-tree jtms (fact-id source-fact)))
                         "out_antecedents" (vector)
                         "alternatives" (vector))))))))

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
