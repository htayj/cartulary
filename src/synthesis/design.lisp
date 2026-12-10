(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(design-clusters-importing sync-design-gate-premises synthesis-target-changes
            impacted-design-entities)))

;;; Layer 3 meets the synthesis revisions: a design cluster pins one revision, so a reweight never
;;; touches it, but the design needs to hear which of its traced targets moved, and its facts follow
;;; the pinned revision's gate through the JTMS gate:<rev> premise.

(defun design-clusters-importing (kb synth-cluster-id)
  "Design cluster records that import SYNTH-CLUSTER-ID, sorted by id."
  (sort (remove-if-not (lambda (cluster)
                         (member synth-cluster-id (cluster-imported-cluster-ids cluster) :test #'string=))
                       (list-cluster-records (kb-backend kb) :layer :app-design))
        #'string< :key #'cluster-id))

(defun sync-design-gate-premises (kb synth-cluster-id)
  "Re-evaluate gate:SYNTH-CLUSTER-ID in every design cluster that imports it and persist the fact
statuses its flip implies (:blocked while the gate is not ready, :active again once it is).
→ the ids of the design clusters whose facts changed status."
  (let ((changed '()))
    (dolist (design (design-clusters-importing kb synth-cluster-id))
      (let ((design-id (cluster-id design)))
        (with-cluster-lock (kb design-id)
          (refresh-cluster-state kb design-id)
          (with-cluster-transaction (kb design-id state)
            (let* ((wm (state-wm state))
                   (updates (remove-if-not (lambda (u) (wm-persisted-fact-p wm (getf u :fact-id)))
                                           (cartulary.jtms:status-updates (state-jtms state)))))
              (when updates
                (let ((changeset (make-changeset :cluster-id design-id :expected-version (state-version state))))
                  (dolist (update updates)
                    (apply #'changeset-update changeset :fact-status update))
                  (commit-to-state kb state changeset)
                  (push design-id changed))))))))
    (sort changed #'string<)))

;;; What moved between two revisions, as seen from a design that traced the older one

(defun derivations-by-target-slug (wm)
  "Hash slug → live derivations of WM that create an entity with that slug (targets and added invariants)."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (derivation (accounting-derivations wm) table)
      (dolist (qid (append (derivation-target-qids derivation) (derivation-added-invariant-qids derivation)))
        (push derivation (gethash (qid-slug qid) table))))))

(defun derivation-signature (derivations)
  (list (sort (remove-duplicates (mapcar (lambda (derivation) (vocab-string (derivation-operator derivation))) derivations)
                                 :test #'string=)
              #'string<)
        (sort (remove-duplicates (loop for derivation in derivations append (copy-list (derivation-source-qids derivation)))
                                 :test #'string=)
              #'string<)))

(defun synthesis-target-changes (a-wm b-wm demoted-sources)
  "Hash A-side target QID → :demoted, :removed or :changed for every target of A's derivations whose
sources were demoted, that no derivation of B creates any more, or whose operator or sources differ."
  (let ((in-a (derivations-by-target-slug a-wm))
        (in-b (derivations-by-target-slug b-wm))
        (changes (make-hash-table :test 'equal)))
    (maphash (lambda (slug derivations)
               (let* ((later (gethash slug in-b))
                      (status (cond ((some (lambda (derivation)
                                             (some (lambda (source) (member source demoted-sources :test #'string=))
                                                   (derivation-source-qids derivation)))
                                           derivations)
                                     :demoted)
                                    ((null later) :removed)
                                    ((not (equal (derivation-signature derivations) (derivation-signature later))) :changed))))
                 (when status
                   (setf (gethash (make-qid (wm-cluster-id a-wm) slug) changes) status))))
             in-a)
    changes))

(defun impacted-design-entities (kb rev-a changes)
  "JSON objects {cluster, entity, via, target, status} for each live realizes or tests-invariant fact of a
design cluster pinned to REV-A whose target is a key of CHANGES, sorted."
  (let ((impacted '()))
    (dolist (design (design-clusters-importing kb rev-a))
      (with-cluster-lock (kb (cluster-id design))
        (dolist (fact (snapshot-facts (state-snapshot (ensure-cluster-state kb (cluster-id design)))))
          (let ((target (object-qid (fact-object fact))))
            (when (and target
                       (member (fact-predicate fact) +traceability-predicates+ :test #'string=)
                       (not (eq (fact-status fact) :retracted))
                       (gethash target changes))
              (push (json-object "cluster" (cluster-id design) "entity" (fact-subject fact)
                                 "via" (fact-predicate fact) "target" target
                                 "status" (vocab-string (fact-status fact)))
                    impacted))))))
    (coerce (sort impacted #'string< :key (lambda (item)
                                             (format nil "~A ~A ~A ~A" (gethash "cluster" item) (gethash "entity" item)
                                                     (gethash "via" item) (gethash "target" item))))
            'vector)))
