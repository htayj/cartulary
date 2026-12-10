(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(apply-derivation recompute-synthesis-gate synthesis-gate-counts unaccounted-by-source-counts)))

;;; Layer 2 guards: a synthesis is only written through derivations, and only about entities
;;; its imported catalogs actually define.

(defmethod tell :before ((kb knowledge-base) (cluster synthesis-cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version))
  (unless *derivation-context*
    (design-violation 'freehand-target-noun cluster nil
                      "A synthesis is written only by apply_derivation; target nouns need a source and an operator."))
  (let ((wm (state-wm (tell-state kb cluster))))
    (dolist (qid (referenced-qids (parse-assertions assertions (cluster-id cluster))))
      (unless (own-qid-p wm qid)
        (check-imported-entity cluster wm qid)))))

(defmethod mutate :before ((kb knowledge-base) (cluster synthesis-cluster)
                           &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore expected-version agent-id source-ref source-anchor-keys untells deletes on-conflict))
  (let ((assertions (parse-optional-assertions facts (cluster-id cluster)))
        (specs (parse-entity-specs entities)))
    (when (or assertions specs)
      (unless *derivation-context*
        (design-violation 'freehand-target-noun cluster nil
                          "A synthesis is written only by apply_derivation; target nouns need a source and an operator."))
      (let ((wm (state-wm (tell-state kb cluster))))
        (dolist (qid (referenced-qids assertions))
          (unless (own-qid-p wm qid)
            (check-imported-entity cluster wm qid)))))))

;;; The synthesis gate

(defun synthesis-gate-counts (state)
  "Plist kind → count over +SYNTHESIS-GATE-FINDING-KINDS+."
  (loop for kind in +synthesis-gate-finding-kinds+
        append (list kind (count-kind state kind))))

(defun recompute-synthesis-gate (kb state &key agent-id)
  "Commit gate :ready iff no unaccounted source, unaligned homonym, invariant conflict or stale
derivation remains; a ready synthesis that regresses drops to :draft. → the current state."
  (let* ((cluster (state-cluster state))
         (counts (synthesis-gate-counts state))
         (ready (loop for (nil count) on counts by #'cddr always (zerop count)))
         (current (cluster-gate-status cluster))
         (target (cond (ready :ready) ((eq current :ready) :draft) (t current))))
    (if (eq target current)
        state
        (let ((changeset (make-changeset :cluster-id (cluster-id cluster) :expected-version (state-version state)
                                         :agent-id agent-id))
              (payload (json-object "from" (vocab-string current) "to" (vocab-string target))))
          (loop for (kind count) on counts by #'cddr
                do (setf (gethash (vocab-string kind) payload) count))
          (changeset-update changeset :cluster-gate :cluster-id (cluster-id cluster) :gate-status target)
          (changeset-insert changeset (make-instance 'event :id (make-uuid-v7) :cluster-id (cluster-id cluster)
                                                            :kind :gate-changed :actor agent-id
                                                            :created-at (now-timestamp) :payload payload))
          (commit-to-state kb state changeset)))))

(defun unaccounted-by-source-counts (wm)
  "JSON object: imported catalog id → number of its entities no derivation accounts for."
  (let ((counts (json-object))
        (unaccounted (unaccounted-source-entities wm)))
    (dolist (imported (source-catalog-imports wm))
      (setf (gethash (wm-cluster-id imported) counts)
            (count (wm-cluster-id imported) unaccounted :key #'entity-cluster-id :test #'string=)))
    counts))

;;; apply_derivation request parsing

(defstruct (target-spec (:copier nil)) qid slug meta-kind canonical-name summary)

(defun parse-target-spec (input cluster-id field)
  (let ((slug (check-slug (input-get input :slug) :field (format nil "~A.slug" field)))
        (name (input-get input :canonical-name)))
    (unless (and (stringp name) (plusp (length (string-trim " " name))))
      (invalid (format nil "~A.canonical_name" field) "A target needs a canonical name."))
    (make-target-spec :qid (make-qid cluster-id slug) :slug slug
                      :meta-kind (as-vocab 'meta-kind (input-get input :meta-kind) (format nil "~A.meta_kind" field))
                      :canonical-name name :summary (input-get input :summary))))

(defstruct (invariant-spec (:copier nil)) qid slug statement family applies-to resolves)

(defun parse-invariant-spec (input cluster-id)
  (let ((statement (input-get input :statement)))
    (unless (and (stringp statement) (plusp (length (string-trim " " statement))))
      (invalid "added_invariants.statement" "An invariant needs a statement."))
    (let ((slug (check-slug (input-get input :slug) :field "added_invariants.slug")))
      (make-invariant-spec
       :qid (make-qid cluster-id slug) :slug slug :statement statement
       :family (as-vocab 'invariant-family (input-get input :invariant-family) "added_invariants.invariant_family")
       :applies-to (mapcar (lambda (ref) (resolve-ref ref cluster-id :field "added_invariants.applies_to"))
                           (as-list (input-get input :applies-to)))
       :resolves (mapcar (lambda (qid) (check-qid qid :field "added_invariants.resolves"))
                         (as-list (input-get input :resolves)))))))

(defun require-field (present field operator)
  (unless present
    (invalid field "~(~A~) requires ~A." operator field)))

(defun check-operator-fields (operator sources target-specs connects by until reason dropped added)
  (ecase operator
    ((:borrow :rename) (require-field (= 1 (length target-specs)) "target" operator))
    (:adapt (require-field (= 1 (length target-specs)) "target" operator)
     (require-field (or dropped added) "dropped_invariants or added_invariants" operator))
    (:split (require-field (>= (length target-specs) 2) "targets" operator))
    (:merge (require-field (>= (length sources) 2) "source_entities (at least two)" operator)
     (require-field (= 1 (length target-specs)) "target" operator)
     (require-field (some (lambda (spec) (>= (length (invariant-spec-resolves spec)) 2)) added)
                    "added_invariants with resolves" operator))
    (:bridge-new (require-field (= 1 (length target-specs)) "target" operator)
     (require-field (>= (length connects) 2) "connects" operator))
    (:subsumed (require-field by "by" operator))
    (:defer (require-field (and (stringp until) (plusp (length (string-trim " " until)))) "until" operator))
    (:drop (require-field reason "reason" operator))))

(defun own-defined-entity (wm qid)
  (let ((entity (gethash qid (wm-entities wm))))
    (and entity (not (entity-stub-p entity)) entity)))

(defun check-own-or-imported (cluster wm qid field &key extra)
  "QID names a defined entity of this synthesis (or one of EXTRA, created by this derivation) or of an import."
  (cond ((member qid extra :test #'string=) qid)
        ((own-qid-p wm qid)
         (unless (own-defined-entity wm qid)
           (invalid field "~A is not a defined entity of ~A." qid (cluster-id cluster)))
         qid)
        (t (entity-qid (check-imported-entity cluster wm qid)))))

(defun target-owner (wm qid excluded-derivation)
  "An accounting derivation, other than EXCLUDED-DERIVATION, that already targets QID."
  (find-if (lambda (derivation)
             (and (not (eq derivation excluded-derivation))
                  (member qid (append (derivation-target-qids derivation) (derivation-added-invariant-qids derivation))
                          :test #'string=)))
           (accounting-derivations wm)))

;;; apply_derivation

(defun derived-fact (changeset cluster-id subject predicate object premise-id operator now)
  (let ((fact (make-instance 'fact :id (make-uuid-v7) :cluster-id cluster-id :subject subject :predicate predicate
                                   :object object :source-ref (format nil "derivation:~(~A~)" operator)
                                   :created-at now)))
    (changeset-insert changeset fact)
    (changeset-insert changeset (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id fact)
                                                              :support :derivation :rule-name (vocab-string operator)
                                                              :antecedents (and premise-id (list premise-id))
                                                              :created-at now))
    (fact-id fact)))

(defun upsert-target-entity (changeset wm cluster-id qid &key meta-kind canonical-name summary agent-id now)
  (let ((existing (gethash qid (wm-entities wm)))
        (entity (make-entity :cluster-id cluster-id :slug (qid-slug qid) :meta-kind meta-kind
                             :canonical-name canonical-name :summary summary :created-by agent-id :created-at now)))
    (if existing
        (changeset-update changeset :entity-define :qid qid :entity entity)
        (changeset-insert changeset entity))))

(defun inherited-invariants (wm sources dropped)
  (sort (set-difference (remove-duplicates (loop for source in sources append (inherited-invariant-qids wm source))
                                           :test #'string=)
                        dropped :test #'string=)
        #'string<))

(defun apply-derivation (kb synth-cluster-id &key operator source-entities rationale target targets connects by until
                                               reason dropped-invariants added-invariants supersedes agent-id)
  "Route SOURCE-ENTITIES through one of the nine operators. Constructive operators create their
targets with derived-from facts and inherited invariants; dispositions record why a source is
not adopted. Every derived fact hangs off the derivation's premise fact in the JTMS, so
superseding the derivation (which keeps its lineage) retracts them all. The synthesis gate is
recomputed afterwards."
  (let ((synth-cluster-id (check-cluster-id synth-cluster-id :field "synth_cluster"))
        (operator (as-vocab 'derivation-operator operator "operator")))
    (unless (and (stringp rationale) (plusp (length (string-trim " " rationale))))
      (invalid "rationale" "Every derivation needs a rationale."))
    (with-cluster-transaction (kb synth-cluster-id state)
      (let* ((cluster (require-synthesis (state-cluster state)))
             (wm (state-wm state))
             (*derivation-context* (list :operator operator :synth-cluster synth-cluster-id)))
        (check-revision-mutable kb cluster)
        (let* ((profile (or (wm-active-profile wm)
                            (invalid "synth_cluster" "~A has no active synthesis profile." synth-cluster-id)))
               (sources (remove-duplicates (mapcar (lambda (qid) (entity-qid (check-imported-entity cluster wm qid)))
                                                   (as-list source-entities))
                                           :test #'string= :from-end t))
               (target-specs (append (and target (list (parse-target-spec target synth-cluster-id "target")))
                                     (loop for spec in (as-list targets)
                                           collect (parse-target-spec spec synth-cluster-id "targets"))))
               (target-qids (mapcar #'target-spec-qid target-specs))
               (added (mapcar (lambda (spec) (parse-invariant-spec spec synth-cluster-id)) (as-list added-invariants)))
               (added-qids (mapcar #'invariant-spec-qid added))
               (dropped (mapcar (lambda (qid) (check-qid qid :field "dropped_invariants")) (as-list dropped-invariants)))
               (connects (mapcar (lambda (qid) (check-own-or-imported cluster wm (check-qid qid :field "connects") "connects"))
                                 (as-list connects)))
               (by (mapcar (lambda (qid) (check-own-or-imported cluster wm (check-qid qid :field "by") "by"
                                                                :extra target-qids))
                           (as-list by)))
               (reason (and reason (as-vocab 'drop-reason reason "reason")))
               (superseded (and supersedes
                                (let ((old (wm-derivation wm (check-uuid supersedes :field "supersedes"))))
                                  (unless (and old (member (derivation-status old) '(:active :stale-needs-review)))
                                    (invalid "supersedes" "~A is not a live derivation of ~A." supersedes synth-cluster-id))
                                  old)))
               (now (now-timestamp))
               (derivation-id (make-uuid-v7))
               (lineage-id (if superseded (derivation-lineage-id superseded) (make-uuid-v7)))
               (inheriting (member operator +inheriting-operators+))
               (changeset (make-changeset :cluster-id synth-cluster-id :expected-version (state-version state)
                                          :agent-id agent-id)))
          (check-operator-fields operator sources target-specs connects by until reason dropped added)
          (when (and target-specs (member operator +disposition-operators+))
            (invalid "target" "~(~A~) is a disposition; it creates no target." operator))
          (when (/= (length (remove-duplicates (append target-qids added-qids) :test #'string=))
                    (+ (length target-qids) (length added-qids)))
            (invalid "target" "Targets and added invariants need distinct slugs."))
          (let ((inheritable (remove-duplicates (loop for source in sources append (inherited-invariant-qids wm source))
                                                :test #'string=)))
            (dolist (qid dropped)
              (unless (member qid inheritable :test #'string=)
                (invalid "dropped_invariants" "~A is not an invariant of the source entities." qid))))
          (dolist (spec added)
            (dolist (qid (invariant-spec-applies-to spec))
              (check-own-or-imported cluster wm qid "added_invariants.applies_to" :extra target-qids))
            (dolist (qid (invariant-spec-resolves spec))
              (if (own-qid-p wm qid)
                  (let ((entity (own-defined-entity wm qid)))
                    (unless (and entity (eq :invariant (entity-meta-kind entity)))
                      (invalid "added_invariants.resolves" "~A is not an invariant of ~A." qid synth-cluster-id)))
                  (check-imported-entity cluster wm qid :meta-kind :invariant :field "added_invariants.resolves"))))
          (dolist (qid (append target-qids added-qids))
            (let ((existing (gethash qid (wm-entities wm)))
                  (owner (target-owner wm qid superseded)))
              (when owner
                (invalid "target" "~A is already derived by ~A; supersede that derivation instead."
                         qid (derivation-id owner)))
              (when (and existing (member qid added-qids :test #'string=)
                         (not (eq :invariant (entity-meta-kind existing))))
                (invalid "added_invariants.slug" "~A already names a ~(~A~)." qid (entity-meta-kind existing)))))
          (when superseded
            (let ((jtms (state-jtms state)))
              (alexandria:when-let ((premise (derivation-jtms-fact-id superseded)))
                (when (cartulary.jtms:node-known-p jtms premise)
                  (cartulary.jtms:retract-node jtms premise)
                  (dolist (update (remove-if-not (lambda (u) (wm-persisted-fact-p wm (getf u :fact-id)))
                                                 (cartulary.jtms:status-updates jtms :retracted-at now)))
                    (apply #'changeset-update changeset :fact-status update))))
              (changeset-update changeset :derivation-status :derivation-id (derivation-id superseded)
                                                             :status :superseded)))
          (let ((premise-id (derived-fact changeset synth-cluster-id (first sources) "derivation"
                                          (make-literal-object derivation-id) nil operator now)))
            (dolist (spec target-specs)
              (upsert-target-entity changeset wm synth-cluster-id (target-spec-qid spec)
                                    :meta-kind (target-spec-meta-kind spec)
                                    :canonical-name (target-spec-canonical-name spec)
                                    :summary (target-spec-summary spec) :agent-id agent-id :now now)
              (dolist (source sources)
                (derived-fact changeset synth-cluster-id (target-spec-qid spec) "derived-from"
                              (make-entity-object source) premise-id operator now))
              (when inheriting
                (dolist (invariant (inherited-invariants wm sources dropped))
                  (derived-fact changeset synth-cluster-id (target-spec-qid spec) "inherits-invariant"
                                (make-entity-object invariant) premise-id operator now))))
            (dolist (qid connects)
              (derived-fact changeset synth-cluster-id (first target-qids) "connects" (make-entity-object qid)
                            premise-id operator now))
            (dolist (source sources)
              (ecase operator
                ((:borrow :adapt :split :merge :rename :bridge-new))
                (:subsumed (dolist (qid by)
                             (derived-fact changeset synth-cluster-id source "subsumed-by" (make-entity-object qid)
                                           premise-id operator now)))
                (:defer (derived-fact changeset synth-cluster-id source "deferred-until" (make-literal-object until)
                                      premise-id operator now))
                (:drop (derived-fact changeset synth-cluster-id source "dropped-for"
                                     (make-literal-object (vocab-string reason)) premise-id operator now))))
            (dolist (spec added)
              (let ((qid (invariant-spec-qid spec)))
                (upsert-target-entity changeset wm synth-cluster-id qid :meta-kind :invariant
                                      :canonical-name (invariant-spec-slug spec) :summary (invariant-spec-statement spec)
                                      :agent-id agent-id :now now)
                (derived-fact changeset synth-cluster-id qid "statement" (make-literal-object (invariant-spec-statement spec))
                              premise-id operator now)
                (derived-fact changeset synth-cluster-id qid "invariant-family"
                              (make-literal-object (vocab-string (invariant-spec-family spec))) premise-id operator now)
                (dolist (target (invariant-spec-applies-to spec))
                  (derived-fact changeset synth-cluster-id qid "applies-to" (make-entity-object target)
                                premise-id operator now))
                (dolist (resolved (invariant-spec-resolves spec))
                  (derived-fact changeset synth-cluster-id qid "resolves" (make-entity-object resolved)
                                premise-id operator now))))
            (changeset-insert changeset
                              (make-instance 'derivation
                                             :id derivation-id :lineage-id lineage-id :synth-cluster-id synth-cluster-id
                                             :profile-id (synthesis-profile-id profile) :operator operator
                                             :source-qids sources :target-qids target-qids
                                             :dropped-invariant-qids dropped :added-invariant-qids added-qids
                                             :by-qids by :connects-qids connects :until until :drop-reason reason
                                             :rationale rationale :jtms-fact-id premise-id
                                             :supersedes-id (and superseded (derivation-id superseded))
                                             :status :active :created-by agent-id :created-at now))
            (changeset-insert changeset
                              (make-instance 'event :id (make-uuid-v7) :cluster-id synth-cluster-id
                                                    :kind :derivation-applied :actor agent-id :created-at now
                                                    :payload (json-object "derivation_id" derivation-id
                                                                          "lineage_id" lineage-id
                                                                          "operator" (vocab-string operator)
                                                                          "source_entities" (coerce sources 'vector)
                                                                          "supersedes" (if superseded
                                                                                           (derivation-id superseded)
                                                                                           'null))))
            (let* ((new-state (recompute-synthesis-gate kb (commit-to-state kb state changeset) :agent-id agent-id))
                   (new-wm (state-wm new-state)))
              (list :derivation-id derivation-id
                    :lineage-id lineage-id
                    :derived-entity-ids (sort (append (copy-list target-qids) (copy-list added-qids)) #'string<)
                    :active-invariant-conflicts (findings-of-kind (state-findings new-state) :invariant-conflict)
                    :unaccounted-by-source-counts (unaccounted-by-source-counts new-wm)
                    :unaligned-homonyms (count-kind new-state :unaligned-homonym)
                    :gate-status (cluster-gate-status (state-cluster new-state))
                    :cluster-version (state-version new-state)))))))))
