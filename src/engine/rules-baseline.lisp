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
    (or (null entity) (and (entity-stub-p entity) (not (entity-tombstoned-p entity))))))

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
  "Defined non-tombstoned entities lacking live facts for predicates their type's schema-card closure expects."
  (loop for entity being the hash-values of (wm-entities wm)
        for type = (entity-type-slug entity)
        when (and type (not (entity-stub-p entity)) (not (entity-tombstoned-p entity)))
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
  "Live facts with distinct positive objects for one subject on a single-valued predicate."
  (loop for (subject . predicate) being the hash-keys of (wm-facts-by-subject-predicate wm)
          using (hash-value facts)
        when (and (rest facts) (wm-single-valued-p wm predicate))
          append (let* ((positive (remove-if (lambda (fact) (absent-object-p (fact-object fact))) facts))
                        (distinct (remove-duplicates positive :key #'fact-object-key :test #'string=)))
                   (when (rest distinct)
                     (list (make-finding*
                            :single-valued-contradiction (wm-cluster-id wm) (list subject)
                            :severity :blocking
                            :detail (json-object
                                     "predicate" predicate
                                     "fact_ids" (coerce (sort (mapcar #'fact-id positive) #'string<) 'vector)
                                     "values" (map 'vector (lambda (fact)
                                                             (encode-field-value :object-ref (fact-object fact)))
                                                   (sort (copy-list distinct) #'string< :key #'fact-object-key)))))))))

(define-finding-rule absence-contradictions (wm)
  "Live absent fact combined with one or more live positive facts for one subject and predicate."
  (loop for (subject . predicate) being the hash-keys of (wm-facts-by-subject-predicate wm)
          using (hash-value facts)
        when (rest facts)
          append (let ((absent (remove-if-not (lambda (fact) (absent-object-p (fact-object fact))) facts))
                       (positive (remove-if (lambda (fact) (absent-object-p (fact-object fact))) facts)))
                   (when (and absent positive)
                     (let ((distinct (remove-duplicates facts :key #'fact-object-key :test #'string=)))
                       (list (make-finding*
                              :absence-contradiction (wm-cluster-id wm) (list subject)
                              :severity :blocking
                              :detail (json-object
                                       "predicate" predicate
                                       "fact_ids" (coerce (sort (mapcar #'fact-id facts) #'string<) 'vector)
                                       "absent_fact_ids" (coerce (sort (mapcar #'fact-id absent) #'string<) 'vector)
                                       "positive_fact_ids" (coerce (sort (mapcar #'fact-id positive) #'string<) 'vector)
                                       "values" (map 'vector (lambda (fact)
                                                               (encode-field-value :object-ref (fact-object fact)))
                                                     (sort (copy-list distinct) #'string< :key #'fact-object-key))))))))))

(defun uncataloged-anchors (wm)
  (wm-anchors-with-status wm :uncataloged))

(define-finding-rule uncataloged-anchor-coverage (wm)
  "Every registered source anchor still neither cataloged nor marked out of scope."
  (when (plusp (hash-table-count (wm-anchors-by-key wm)))
    (let ((severity (if (typep (wm-cluster wm) 'source-catalog-cluster) :blocking :advisory)))
      (mapcar (lambda (anchor)
                (make-finding* :uncataloged-anchor (wm-cluster-id wm) '()
                               :severity severity
                               :detail (json-object "anchor_key" (source-anchor-anchor-key anchor)
                                                    "kind" (vocab-string (source-anchor-kind anchor))
                                                    "locator" (source-anchor-locator anchor))))
              (uncataloged-anchors wm)))))

;;; Advisory schema & inverse predicate lints (:ontology-quality pack)

(define-finding-rule dangling-inverse-predicates (wm :pack :ontology-quality)
  "Predicate definitions that declare an inverse slug without a corresponding predicate-def."
  (when (plusp (hash-table-count (wm-predicate-defs wm)))
    (loop for def being the hash-values of (wm-predicate-defs wm)
          for inverse = (predicate-def-inverse-slug def)
          when (and inverse (null (wm-predicate-def wm inverse)))
            collect (make-finding* :dangling-inverse-predicate (wm-cluster-id wm) '()
                                   :severity :advisory
                                   :detail (json-object "predicate" (predicate-def-slug def)
                                                        "inverse" inverse)))))

(define-finding-rule non-bijective-inverse-predicates (wm :pack :ontology-quality)
  "Multiple predicates declaring the same inverse, or P.inverse=Q while Q.inverse=R/=P."
  (when (plusp (hash-table-count (wm-predicate-defs wm)))
    (let ((by-inverse (make-hash-table :test 'equal))
          (findings '()))
      (loop for def being the hash-values of (wm-predicate-defs wm)
            for slug = (predicate-def-slug def)
            for inverse = (predicate-def-inverse-slug def)
            when inverse
              do (push slug (gethash inverse by-inverse))
                 (let* ((target-def (wm-predicate-def wm inverse))
                        (target-inv (and target-def (predicate-def-inverse-slug target-def))))
                   (when (and target-inv (string/= target-inv slug))
                     (push (make-finding* :non-bijective-inverse-predicate (wm-cluster-id wm) '()
                                          :severity :advisory
                                          :detail (json-object "predicate" slug
                                                               "inverse" inverse
                                                               "inverse_points_to" target-inv
                                                               "reason" "asymmetric-inverse"))
                           findings))))
      (loop for inverse being the hash-keys of by-inverse using (hash-value preds)
            when (rest preds)
              do (push (make-finding* :non-bijective-inverse-predicate (wm-cluster-id wm) '()
                                      :severity :advisory
                                      :detail (json-object "inverse" inverse
                                                           "predicates" (coerce (sort (copy-list preds) #'string<) 'vector)
                                                           "reason" "multiple-inverses"))
                       findings))
      findings)))

(defun literal-object-kind-bucket (object)
  "Coarse datatype bucket for a literal OBJECT so compatible numbers do not false-positive."
  (let ((val (object-literal-value object))
        (dt (object-literal-datatype object)))
    (cond ((eq dt :date) "date")
          ((eq dt :json) "json")
          ((or (eq dt :integer) (eq dt :decimal)) "number")
          ((eq dt :boolean) "boolean")
          ((eq dt :string) "string")
          ((stringp val) "string")
          ((realp val) "number")
          ((or (eq val t) (null val)) "boolean")
          (t "json"))))

(define-finding-rule polymorphic-literal-predicates (wm :pack :ontology-quality)
  "Predicates whose live literal facts mix incompatible literal datatypes (e.g. string and integer)."
  (loop for predicate being the hash-keys of (wm-facts-by-predicate wm) using (hash-value facts)
        when (rest facts)
          append (let ((first-bucket nil)
                       (mixed nil))
                   (dolist (fact facts)
                     (let ((object (fact-object fact)))
                       (when (literal-object-p object)
                         (let ((bucket (literal-object-kind-bucket object)))
                           (cond ((null first-bucket) (setf first-bucket bucket))
                                 ((not (string= bucket first-bucket))
                                  (pushnew first-bucket mixed :test #'string=)
                                  (pushnew bucket mixed :test #'string=)))))))
                   (when mixed
                     (list (make-finding* :polymorphic-literal-predicate (wm-cluster-id wm) '()
                                          :severity :advisory
                                          :detail (json-object "predicate" predicate
                                                               "datatypes" (coerce (sort mixed #'string<) 'vector))))))))

(define-finding-rule undeclared-predicates (wm :pack :ontology-quality)
  "Predicates used in live facts with no predicate-def in a cluster that models ontology entities and declares predicates."
  (when (and (plusp (hash-table-count (wm-predicate-defs wm)))
             (loop for entity being the hash-values of (wm-entities wm)
                   thereis (and (not (entity-stub-p entity))
                                (not (eq (entity-meta-kind entity) :general)))))
    (loop for predicate being the hash-keys of (wm-facts-by-predicate wm) using (hash-value facts)
          when (and (null (wm-predicate-def wm predicate))
                    (null (pillar-predicate predicate)))
            collect (make-finding* :undeclared-predicate (wm-cluster-id wm) '()
                                   :severity :advisory
                                   :detail (json-object "predicate" predicate
                                                        "fact_count" (length facts))))))
