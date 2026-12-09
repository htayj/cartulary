(in-package #:cartulary.engine)

;;; Baseline rule pack, applied to every cluster. Layer packs plug in by adding a
;;; RULE-PACKS method for their cluster class and DEFINE-FINDING-RULEs in that pack;
;;; the single DERIVE-FINDINGS method below runs every pack the cluster names.

(defmethod wm-of ((state null)) nil)

(defmethod derive-findings append (kb (cluster cluster) state)
  (declare (ignore kb))
  (alexandria:when-let ((wm (wm-of state)))
    (run-rule-packs (rule-packs cluster) wm)))

(defun undefined-entity-p (wm qid)
  (let ((entity (gethash qid (wm-entities wm))))
    (or (null entity) (entity-stub-p entity))))

(define-finding-rule dangling-stub-frontier (wm)
  "Own-cluster QIDs referenced by live facts that are stubs or have no entity record."
  (let ((references (make-hash-table :test 'equal)))
    (dolist (fact (wm-live-facts wm))
      (flet ((note (qid)
               (when (and qid (own-qid-p wm qid) (undefined-entity-p wm qid))
                 (push (fact-id fact) (gethash qid references)))))
        (note (fact-subject fact))
        (let ((object (object-qid (fact-object fact))))
          (unless (equal object (fact-subject fact)) (note object)))))
    (loop for qid being the hash-keys of references using (hash-value fact-ids)
          for entity = (gethash qid (wm-entities wm))
          collect (make-finding* :frontier-stub (wm-cluster-id wm) (list qid)
                                 :severity :advisory
                                 :detail (json-object
                                          "referenced_by" (coerce (sort fact-ids #'string<) 'vector)
                                          "inferred_meta_kind"
                                          (if (and entity (not (eq (entity-meta-kind entity) :general)))
                                              (vocab-string (entity-meta-kind entity))
                                              'null))))))

(alexandria:define-constant +taxonomy-parent-predicates+ '("supertype" "is-a")
  :test #'equal
  :documentation "Predicates linking a subtype to its taxonomy parent. A taxonomy root that
children point to via one of these predicates is not flagged as missing it.")

(defun expected-facet-satisfied-p (wm qid predicate)
  (or (wm-facts-about wm qid predicate)
      (and (member predicate +taxonomy-parent-predicates+ :test #'string=)
           (some (lambda (fact) (string= (fact-predicate fact) predicate))
                 (wm-facts-referencing wm qid)))))

(define-finding-rule missing-expected-facets (wm)
  "Defined entities lacking live facts for predicates their type's schema-card closure expects."
  (loop for entity being the hash-values of (wm-entities wm)
        for type = (entity-type-slug entity)
        when (and type (not (entity-stub-p entity)))
          append (let* ((qid (entity-qid entity))
                        (missing (remove-if (lambda (predicate)
                                              (expected-facet-satisfied-p wm qid predicate))
                                            (wm-expected-predicates wm type))))
                   (when missing
                     (list (make-finding* :missing-expected-facet (wm-cluster-id wm) (list qid)
                                          :severity :advisory
                                          :detail (json-object "type" type
                                                               "predicates" (coerce missing 'vector))))))))

(define-finding-rule single-valued-contradictions (wm)
  "Live facts with distinct objects for one subject on a single-valued predicate."
  (loop for (subject . predicate) being the hash-keys of (wm-facts-by-subject-predicate wm)
          using (hash-value facts)
        when (and (rest facts) (wm-single-valued-p wm predicate))
          append (let ((distinct (remove-duplicates facts :key #'fact-object-key :test #'string=)))
                   (when (rest distinct)
                     (list (make-finding*
                            :single-valued-contradiction (wm-cluster-id wm) (list subject)
                            :severity :blocking
                            :detail (json-object
                                     "predicate" predicate
                                     "fact_ids" (coerce (sort (mapcar #'fact-id facts) #'string<) 'vector)
                                     "values" (map 'vector (lambda (fact)
                                                             (encode-field-value :object-ref (fact-object fact)))
                                                   (sort (copy-list distinct) #'string< :key #'fact-object-key)))))))))
