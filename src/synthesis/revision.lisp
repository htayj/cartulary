(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(reweight-synthesis-profile)))

(declaim (ftype function sync-design-gate-premises))

;;; Reweighting forks the next revision (§2.4): alignments, live facts, target entities and
;;; derivations are copied by slug into @rev(N+1) under new ids, derivations keep their lineage
;;; and the profile that produced them, and the new profile becomes the active one. The old
;;; revision becomes immutable simply because its successor now exists.

(defun remap-qid (old-cluster-id new-cluster-id qid)
  (if (and (stringp qid) (string= old-cluster-id (qid-cluster-id qid)))
      (make-qid new-cluster-id (qid-slug qid))
      qid))

(defun fork-record (class record &rest edits)
  "A copy of RECORD whose wire fields EDITS (key value ...) are replaced."
  (let ((json (record->json record)))
    (loop for (key value) on edits by #'cddr
          do (setf (gethash key json) value))
    (json->record class json)))

(defun fork-object-ref (old-id new-id object &optional derivation-map)
  (cond ((entity-object-p object)
         (json-object "entity" (remap-qid old-id new-id (object-qid object))))
        ((and derivation-map (stringp (object-literal-value object)))
         (let ((new-derivation-id (gethash (object-literal-value object) derivation-map)))
           (if new-derivation-id
               (encode-field-value :object-ref (make-literal-object new-derivation-id))
               (encode-field-value :object-ref object))))
        (t (encode-field-value :object-ref object))))

(defun fork-justification-detail (detail anchor-map)
  (cond ((null detail) 'null)
        ((not (hash-table-p detail)) (copy-field-tree detail))
        (t
         (let ((copy (copy-field-tree detail)))
           (multiple-value-bind (aids present) (gethash "anchor_ids" copy)
             (when (and present (or (vectorp aids) (listp aids)))
               (setf (gethash "anchor_ids" copy)
                     (map 'vector
                          (lambda (a)
                            (if (stringp a) (gethash a anchor-map a) a))
                          aids))))
           copy))))

(defun fork-revision-records (state new-id)
  "All records of STATE's synthesis re-keyed into NEW-ID. → records-plist."
  (let* ((snapshot (state-snapshot state))
         (old-id (state-cluster-id state))
         (fact-map (make-hash-table :test 'equal))
         (deriv-map (make-hash-table :test 'equal))
         (anchor-map (make-hash-table :test 'equal))
         (live (remove-if-not #'live-fact-p (snapshot-facts snapshot))))
    (dolist (fact live)
      (setf (gethash (fact-id fact) fact-map) (make-uuid-v7)))
    (dolist (derivation (accounting-derivations (state-wm state)))
      (setf (gethash (derivation-id derivation) deriv-map) (make-uuid-v7)))
    (dolist (anchor (snapshot-anchors snapshot))
      (setf (gethash (source-anchor-id anchor) anchor-map) (make-uuid-v7)))
    (flet ((qid (qid) (remap-qid old-id new-id qid))
           (qids (list) (coerce (mapcar (lambda (qid) (remap-qid old-id new-id qid)) list) 'vector))
           (new-fact-id (id) (gethash id fact-map id))
           (new-anchor-id (id) (gethash id anchor-map id)))
      (list
       :entities (loop for entity in (snapshot-entities snapshot)
                       unless (entity-stub-p entity)
                         collect (fork-record 'entity entity "qid" (qid (entity-qid entity)) "cluster" new-id))
       :anchors (loop for anchor in (snapshot-anchors snapshot)
                      collect (fork-record 'source-anchor anchor
                                           "id" (new-anchor-id (source-anchor-id anchor))
                                           "cluster" new-id))
       :facts (loop for fact in live
                    collect (fork-record 'fact fact "id" (new-fact-id (fact-id fact)) "cluster" new-id
                                                    "subject" (qid (fact-subject fact))
                                                    "anchor_ids" (coerce (mapcar #'new-anchor-id (fact-anchor-ids fact))
                                                                         'vector)
                                                    "object" (fork-object-ref old-id new-id (fact-object fact)
                                                                              (and (string= "derivation" (fact-predicate fact))
                                                                                   deriv-map))))
       :justifications (loop for justification in (snapshot-justifications snapshot)
                             when (gethash (justification-fact-id justification) fact-map)
                               collect (fork-record 'justification justification
                                                    "id" (make-uuid-v7)
                                                    "fact_id" (new-fact-id (justification-fact-id justification))
                                                    "antecedents" (coerce (mapcar #'new-fact-id (justification-antecedents justification))
                                                                          'vector)
                                                    "out_antecedents" (coerce (mapcar #'new-fact-id (justification-out-antecedents justification))
                                                                              'vector)
                                                    "detail" (fork-justification-detail (justification-detail justification)
                                                                                        anchor-map)))
       :alignments (loop for alignment in (snapshot-alignments snapshot)
                         collect (fork-record 'alignment alignment "id" (make-uuid-v7) "synth_cluster" new-id))
       :derivations (loop for derivation in (accounting-derivations (state-wm state))
                          collect (fork-record 'derivation derivation
                                               "id" (gethash (derivation-id derivation) deriv-map) "synth_cluster" new-id
                                               "target_entities" (qids (derivation-target-qids derivation))
                                               "added_invariants" (qids (derivation-added-invariant-qids derivation))
                                               "by" (qids (derivation-by-qids derivation))
                                               "connects" (qids (derivation-connects-qids derivation))
                                               "jtms_fact_id" (if (derivation-jtms-fact-id derivation)
                                                                  (new-fact-id (derivation-jtms-fact-id derivation))
                                                                  'null)
                                               "supersedes" 'null
                                               "status" "active"))
       :schema-cards (mapcar (lambda (card) (fork-record 'schema-card card "cluster" new-id))
                             (snapshot-schema-cards snapshot))
       :predicate-defs (mapcar (lambda (definition) (fork-record 'predicate-def definition "cluster" new-id))
                               (snapshot-predicate-defs snapshot))
       :rules (mapcar (lambda (rule) (fork-record 'rule rule "cluster" new-id))
                      (snapshot-rules snapshot))))))

(defun check-reweight-weights (cluster weights)
  (let ((alist (weights-alist weights)))
    (dolist (entry alist)
      (unless (member (car entry) (cluster-imported-cluster-ids cluster) :test #'string=)
        (invalid "source_weights" "~A is not a source ~A imports." (car entry) (cluster-id cluster)))
      (unless (or (null (cdr entry)) (and (realp (cdr entry)) (<= 0 (cdr entry) 1)))
        (invalid "source_weights" "The weight of ~A must be null or within [0, 1]." (car entry))))
    alist))

(defun flag-stale-derivations (kb cluster records profile)
  "Mark the forked derivations whose sources now have a heavier aligned counterpart as awaiting review,
judged on a WM built from the not yet committed records."
  (let* ((snapshot (make-cluster-snapshot :cluster cluster
                                          :entities (getf records :entities) :facts (getf records :facts)
                                          :justifications (getf records :justifications)
                                          :anchors (getf records :anchors)
                                          :alignments (getf records :alignments) :profiles (list profile)
                                          :derivations (getf records :derivations)
                                          :rules (getf records :rules)))
         (wm (build-wm-index snapshot :imports (import-snapshots kb cluster)))
         (stale (mapcar (lambda (item) (gethash "derivation_id" item)) (stale-derivations-to-review wm))))
    (dolist (derivation (getf records :derivations))
      (when (member (derivation-id derivation) stale :test #'string=)
        (setf (derivation-status derivation) :stale-needs-review)))))

(defun reweight-synthesis-profile (kb synth-cluster-id &key profile-name source-weights design-axes agent-id)
  "Fork SYNTH-CLUSTER-ID into its next revision under PROFILE-NAME and SOURCE-WEIGHTS. The new revision's
gate is :stale-under-reweight while any derivation awaits review.
→ (:new-revision-id :stale-derivations-to-review :high-weight-candidates-to-promote)."
  (let ((synth-cluster-id (check-cluster-id synth-cluster-id :field "synth_cluster")))
    (unless (and (stringp profile-name) (plusp (length (string-trim " " profile-name))))
      (invalid "profile_name" "A profile needs a name."))
    (let ((new-id (with-cluster-transaction (kb synth-cluster-id state)
                    (let* ((cluster (require-synthesis (state-cluster state)))
                           (revision (or (cluster-id-revision synth-cluster-id)
                                         (invalid "synth_cluster" "~A names no revision; use ~A@revN."
                                                  synth-cluster-id synth-cluster-id)))
                           (new-id (cluster-id-at-revision synth-cluster-id (1+ revision)))
                           (weights (check-reweight-weights cluster source-weights))
                           (now (now-timestamp)))
                      (check-revision-mutable kb cluster)
                      (let* ((records (fork-revision-records state new-id))
                             (profile (make-instance 'synthesis-profile
                                                     :id (make-uuid-v7) :synth-cluster-id new-id
                                                     :profile-name profile-name :source-weights weights
                                                     :design-axes design-axes :active-p t :created-at now))
                             (new-cluster (make-cluster-instance
                                           :layer-kind :synthesis :id new-id
                                           :description (cluster-description cluster) :prefix (cluster-prefix cluster)
                                           :parent-revision-id synth-cluster-id
                                           :imported-cluster-ids (cluster-imported-cluster-ids cluster)
                                           :gate-status :stale-under-reweight :created-at now))
                             (changeset (make-changeset :cluster-id new-id :expected-version 0 :agent-id agent-id
                                                        :cluster-record new-cluster)))
                        (flag-stale-derivations kb new-cluster records profile)
                        (dolist (record (append (getf records :schema-cards) (getf records :predicate-defs)
                                                (getf records :rules)))
                          (changeset-upsert changeset record))
                        (dolist (record (append (getf records :anchors) (getf records :entities) (getf records :facts)
                                                (getf records :justifications) (getf records :alignments)
                                                (list profile) (getf records :derivations)))
                          (changeset-insert changeset record))
                        (changeset-insert changeset
                                          (make-instance 'event :id (make-uuid-v7) :cluster-id new-id
                                                                :kind :cluster-created :actor agent-id :created-at now
                                                                :payload (json-object
                                                                          "layer_kind" "synthesis"
                                                                          "imports" (coerce (cluster-imported-cluster-ids cluster) 'vector)
                                                                          "parent_revision" synth-cluster-id)))
                        (changeset-insert changeset
                                          (make-instance 'event :id (make-uuid-v7) :cluster-id new-id
                                                                :kind :profile-reweighted :actor agent-id :created-at now
                                                                :payload (json-object "from_revision" synth-cluster-id
                                                                                      "profile_name" profile-name)))
                        (handler-case (commit-changeset (kb-backend kb) changeset)
                          (stale-cluster-version ()
                            (error 'revision-immutable :cluster-id synth-cluster-id :superseded-by new-id
                                                       :message (format nil "~A was superseded by ~A." synth-cluster-id new-id))))
                        new-id)))))
      (let* ((state (refresh-cluster-state kb new-id))
             (state (recompute-synthesis-gate kb state :agent-id agent-id))
             (wm (state-wm state)))
        (sync-design-gate-premises kb new-id)
        (list :new-revision-id new-id
              :stale-derivations-to-review (coerce (stale-derivations-to-review wm) 'vector)
              :high-weight-candidates-to-promote (coerce (high-weight-candidates-to-promote wm) 'vector))))))
