(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(require-synthesis check-imported-entity record-alignment)))

(defun require-synthesis (cluster)
  (unless (typep cluster 'synthesis-cluster)
    (invalid "synth_cluster" "~A is a ~(~A~) cluster, not a synthesis." (cluster-id cluster) (cluster-layer-kind cluster)))
  cluster)

(defun check-imported-entity (cluster wm qid &key meta-kind (field "qid"))
  "The non-stub entity QID of a source catalog CLUSTER imports, else PHANTOM-IMPORT.
With META-KIND, the entity must also be of that meta-kind."
  (let* ((qid (check-qid qid :field field))
         (owner (qid-cluster-id qid))
         (imported (wm-imported wm owner))
         (entity (and imported (source-catalog-cluster-p (wm-cluster imported)) (gethash qid (wm-entities imported)))))
    (flet ((phantom (control &rest arguments)
             (apply #'design-violation 'phantom-import cluster qid control arguments)))
      (cond ((not (member owner (cluster-imported-cluster-ids cluster) :test #'string=))
             (phantom "~A is not in a source catalog ~A imports." qid (cluster-id cluster)))
            ((null entity) (phantom "~A does not exist in ~A." qid owner))
            ((entity-stub-p entity) (phantom "~A is an uncataloged stub in ~A." qid owner))
            ((and meta-kind (not (eq meta-kind (entity-meta-kind entity))))
             (invalid field "~A is a ~(~A~), not a ~(~A~)." qid (entity-meta-kind entity) meta-kind))
            (t entity)))))

(defun count-kind (state kind)
  (count-findings (state-findings state) kind))

(defun record-alignment (kb synth-cluster-id &key left right alignment-rel distinguishing-invariants notes agent-id)
  "Record how two entities of different imported catalogs relate. Alignments are facts about the
sources, independent of any preference profile. → (:alignment-id :cleared-findings :remaining-unaligned-homonyms)."
  (let ((synth-cluster-id (check-cluster-id synth-cluster-id :field "synth_cluster"))
        (rel (as-vocab 'alignment-rel alignment-rel "alignment_rel")))
    (with-cluster-transaction (kb synth-cluster-id state)
      (let* ((cluster (require-synthesis (state-cluster state)))
             (wm (state-wm state)))
        (check-revision-mutable kb cluster)
        (let* ((left-entity (check-imported-entity cluster wm left))
               (right-entity (check-imported-entity cluster wm right))
               (invariants (mapcar (lambda (qid) (entity-qid (check-imported-entity cluster wm qid :meta-kind :invariant
                                                                                       :field "distinguishing_invariants")))
                                   (as-list distinguishing-invariants)))
               (before (count-kind state :unaligned-homonym))
               (now (now-timestamp))
               (alignment-id (make-uuid-v7)))
          (when (string= (entity-cluster-id left-entity) (entity-cluster-id right-entity))
            (invalid "right" "~A and ~A are in the same source; alignments relate different sources." left right))
          (alexandria:when-let ((existing (first (wm-alignments-between wm left right))))
            (invalid "right" "~A and ~A are already aligned (~A, ~(~A~))."
                     left right (alignment-id existing) (alignment-alignment-rel existing)))
          (let ((changeset (make-changeset :cluster-id synth-cluster-id :expected-version (state-version state)
                                           :agent-id agent-id)))
            (changeset-insert changeset
                              (make-instance 'alignment :id alignment-id :synth-cluster-id synth-cluster-id
                                                        :left-qid left :right-qid right :alignment-rel rel
                                                        :distinguishing-invariant-qids invariants :notes notes
                                                        :asserted-by agent-id :created-at now))
            (changeset-insert changeset
                              (make-instance 'event :id (make-uuid-v7) :cluster-id synth-cluster-id
                                                    :kind :alignment-recorded :actor agent-id :created-at now
                                                    :payload (json-object "alignment_id" alignment-id "left" left
                                                                          "right" right "alignment_rel" (vocab-string rel))))
            (let* ((new-state (recompute-synthesis-gate kb (commit-to-state kb state changeset) :agent-id agent-id))
                   (after (count-kind new-state :unaligned-homonym)))
              (list :alignment-id alignment-id
                    :cleared-findings (max 0 (- before after))
                    :remaining-unaligned-homonyms after))))))))
