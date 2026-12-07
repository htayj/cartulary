(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+gate-finding-kinds+ uncataloged-anchors concept-ancestors signature-stub-meta-kinds)))

;;; Layer 1 rule pack: anchor coverage, four-pillar completeness, behavioral coverage of
;;; concepts and competency questions. Together with the baseline frontier these are the
;;; four catalog gate counters.

(defmethod rule-packs append ((cluster source-catalog-cluster))
  '(:catalog :ontology-quality))

(alexandria:define-constant +gate-finding-kinds+
    '((:uncataloged-anchors :uncataloged-anchor)
      (:frontier-stubs :frontier-stub)
      (:four-pillar-schema-gaps :four-pillar-gap :missing-behavioral-facets)
      (:unanswered-competency-questions :unanswered-cq))
  :test #'equal
  :documentation "Gate counter → finding kinds it counts.")

(defun uncataloged-anchors (wm)
  (sort (remove-if-not (lambda (anchor) (eq (source-anchor-coverage-status anchor) :uncataloged))
                       (alexandria:hash-table-values (wm-anchors-by-key wm)))
        #'string< :key #'source-anchor-anchor-key))

(define-finding-rule uncataloged-anchor-coverage (wm :pack :catalog)
  "Every source anchor still neither cataloged nor marked out of scope."
  (mapcar (lambda (anchor)
            (make-finding* :uncataloged-anchor (wm-cluster-id wm) '()
                           :detail (json-object "anchor_key" (source-anchor-anchor-key anchor)
                                                "kind" (vocab-string (source-anchor-kind anchor))
                                                "locator" (source-anchor-locator anchor))))
          (uncataloged-anchors wm)))

(define-finding-rule four-pillar-schema-gaps (wm :pack :catalog)
  "Defined pillar entities missing a required facet of their pillar."
  (loop for meta-kind in +pillar-meta-kinds+
        append (loop for entity in (wm-entities-of-meta-kind wm meta-kind)
                     for missing = (pillar-missing-facets wm entity)
                     when missing
                       collect (make-finding* :four-pillar-gap (wm-cluster-id wm) (list (entity-qid entity))
                                              :detail (json-object "meta_kind" (vocab-string meta-kind)
                                                                   "facets" (coerce missing 'vector))))))

(defun concept-ancestors (wm qid)
  "QID and every concept reachable through supertype facts, cycle-safe."
  (let ((seen '()) (queue (list qid)))
    (loop while queue
          do (let ((next (pop queue)))
               (unless (member next seen :test #'string=)
                 (push next seen)
                 (dolist (parent (wm-values wm next "supertype"))
                   (when (stringp parent) (push parent queue))))))
    (nreverse seen)))

(defun behavior-references (wm)
  "→ (values concepts-referenced-by-an-operation concepts-referenced-by-an-invariant), hash sets."
  (let ((operations (make-hash-table :test 'equal))
        (invariants (make-hash-table :test 'equal)))
    (dolist (fact (wm-live-facts wm))
      (let ((target (object-qid (fact-object fact)))
            (subject (gethash (fact-subject fact) (wm-entities wm))))
        (when (and target subject (not (entity-stub-p subject)))
          (case (entity-meta-kind subject)
            (:operation (setf (gethash target operations) t))
            (:invariant (setf (gethash target invariants) t))))))
    (values operations invariants)))

(define-finding-rule missing-behavioral-facets (wm :pack :catalog)
  "Concepts that no operation and no invariant reference, directly or through a supertype."
  (multiple-value-bind (operations invariants) (behavior-references wm)
    (loop for concept in (wm-entities-of-meta-kind wm :concept)
          for lineage = (concept-ancestors wm (entity-qid concept))
          for missing = (append (unless (some (lambda (qid) (gethash qid operations)) lineage) '("operation"))
                                (unless (some (lambda (qid) (gethash qid invariants)) lineage) '("invariant")))
          when missing
            collect (make-finding* :missing-behavioral-facets (wm-cluster-id wm) (list (entity-qid concept))
                                   :detail (json-object "missing" (coerce missing 'vector))))))

(define-finding-rule unanswered-competency-questions (wm :pack :catalog)
  "Attached competency questions not yet answered or marked unsupported."
  (loop for resolution being the hash-values of (wm-cq-resolutions wm)
        when (eq (cq-resolution-status resolution) :unanswered)
          collect (make-finding* :unanswered-cq (wm-cluster-id wm) '()
                                 :detail (json-object "cq_code" (cq-resolution-cq-code resolution)))))

;;; Signature-aware frontier: an undefined target of a typed facet becomes a stub of the
;;; meta-kind that facet expects (an operation's mutates → :concept, preserves-invariants
;;; → :invariant), so the frontier says what is missing and not only that something is.

(defun signature-stub-meta-kinds (wm assertions)
  "Alist (qid . meta-kind) for own-cluster entity objects of typed facets in ASSERTIONS that are
undefined or still :general stubs in WM. The first typed mention wins."
  (let ((typed '()))
    (dolist (assertion assertions)
      (let* ((target (object-qid (assertion-object assertion)))
             (meta-kind (fourth (pillar-predicate (assertion-predicate assertion))))
             (existing (and target (gethash target (wm-entities wm)))))
        (when (and target meta-kind (own-qid-p wm target)
                   (or (null existing)
                       (and (entity-stub-p existing) (eq (entity-meta-kind existing) :general)))
                   (not (assoc target typed :test #'string=)))
          (push (cons target meta-kind) typed))))
    (nreverse typed)))
