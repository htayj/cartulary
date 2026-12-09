(in-package #:cartulary.engine)

(defun make-finding* (kind cluster-id subjects &key (severity :blocking) detail)
  (make-instance 'finding :kind kind :cluster-id cluster-id :subjects subjects
                          :severity severity :detail detail))

(defun finding-identity (finding)
  "Canonical text of everything that distinguishes FINDING."
  (format nil "~A|~A|~{~A~^ ~}|~A"
          (vocab-string (finding-kind finding)) (finding-cluster-id finding) (finding-subjects finding)
          (if (finding-detail finding) (json-string (finding-detail finding)) "")))

(defun finding-primary-key (finding)
  (apply #'concatenate 'string (finding-cluster-id finding)
         (loop for subject in (finding-subjects finding) collect " " collect subject)))

(defun normalize-findings (findings)
  "Deduplicate FINDINGS and sort them by kind (vocabulary order), then cluster and subjects,
then canonical identity. Full identities are only computed among findings that tie."
  (let ((decorated (sort (mapcar (lambda (finding)
                                   (list (position (finding-kind finding) +finding-kinds+)
                                         (finding-primary-key finding)
                                         finding))
                                 findings)
                         (lambda (a b)
                           (or (< (first a) (first b))
                               (and (= (first a) (first b)) (string< (second a) (second b))))))))
    (loop while decorated
          append (let* ((head (first decorated))
                        (group (loop while (and decorated
                                                (= (first (first decorated)) (first head))
                                                (string= (second (first decorated)) (second head)))
                                     collect (third (pop decorated)))))
                   (if (rest group)
                       (mapcar #'cdr
                               (remove-duplicates
                                (sort (mapcar (lambda (finding) (cons (finding-identity finding) finding)) group)
                                      #'string< :key #'car)
                                :key #'car :test #'string=))
                       group)))))

(defun derive-cluster-findings (kb cluster state)
  "DERIVE-FINDINGS for CLUSTER, deduplicated and deterministically ordered."
  (normalize-findings (derive-findings kb cluster state)))

(defun findings-of-kind (findings kind)
  (remove kind findings :key #'finding-kind :test-not #'eq))

(defun count-findings (findings kind)
  (count kind findings :key #'finding-kind))

(defun finding-counts (findings)
  "Alist (kind . count) for the kinds present, in vocabulary order."
  (loop for kind in +finding-kinds+
        for n = (count-findings findings kind)
        when (plusp n) collect (cons kind n)))

(defun finding-counts-json (findings)
  "The get_gaps \"counts\" object."
  (let ((counts (json-object)))
    (loop for (kind . n) in (finding-counts findings)
          do (setf (gethash (vocab-string kind) counts) n))
    counts))

(defun filter-findings (findings &key kinds subjects)
  "FINDINGS of one of KINDS (when given) that mention one of SUBJECTS (when given)."
  (remove-if-not (lambda (finding)
                   (and (or (null kinds) (member (finding-kind finding) kinds))
                        (or (null subjects)
                            (intersection subjects (finding-subjects finding) :test #'string=))))
                 findings))

(defun target-subjects (wm target)
  "QIDs a get_gaps TARGET selects: the entity it names, else every entity of the type it names."
  (let ((qid (resolve-ref target (wm-cluster-id wm) :field "target")))
    (cond ((wm-entity wm qid) (list qid))
          ((and (valid-slug-p target)
                (or (wm-schema-card wm target) (gethash target (wm-entities-by-type wm))))
           (mapcar #'entity-qid (wm-entities-of-type wm target)))
          (t (list qid)))))

(defun findings-for-target (wm findings target &key kinds)
  (filter-findings findings :kinds kinds :subjects (and target (target-subjects wm target))))

;;; Anti-neglect envelope (tell / catalog_entity results)

(defun possible-duplicate-entry (query candidates)
  (json-object "query" query "candidates" (map 'vector #'wire-form candidates)))

(defun anti-neglect-envelope (findings &key subjects possible-duplicates)
  "Result plist fragment with the four envelope fields, scoped to SUBJECTS when given.
POSSIBLE-DUPLICATES: list of POSSIBLE-DUPLICATE-ENTRY objects."
  (let ((scoped (normalize-findings (if subjects (filter-findings findings :subjects subjects) findings))))
    (list :missing-expected-facets
          (loop for finding in (findings-of-kind scoped :missing-expected-facet)
                for detail = (finding-detail finding)
                collect (json-object "entity" (first (finding-subjects finding))
                                     "type" (gethash "type" detail)
                                     "predicates" (gethash "predicates" detail)))
          :frontier-stubs
          (mapcar (lambda (finding) (first (finding-subjects finding)))
                  (findings-of-kind scoped :frontier-stub))
          :active-contradictions (filter-findings scoped :kinds '(:single-valued-contradiction :absence-contradiction))
          :possible-duplicates possible-duplicates)))

;;; Ontology-quality pack: advisory lints over modeled ontology entities (every meta-kind but
;;; :general). They never feed a gate counter.

(defmethod rule-packs append ((cluster general-cluster))
  '(:ontology-quality))

(defmethod rule-packs append ((cluster app-design-cluster))
  '(:ontology-quality))

(alexandria:define-constant +taxonomy-predicates+ '("supertype" "is-a" "subsumes") :test #'equal)

(alexandria:define-constant +flat-taxonomy-min-concepts+ 15)

(alexandria:define-constant +isolation-min-entities+ 3)

(alexandria:define-constant +sentence-predicate-min-segments+ 4)

(defun ontology-entity-p (entity)
  (and (not (entity-stub-p entity)) (not (eq (entity-meta-kind entity) :general))))

(defun wm-ontology-entities (wm)
  (sort (remove-if-not #'ontology-entity-p (alexandria:hash-table-values (wm-entities wm)))
        #'string< :key #'entity-qid))

(defun blank-string-p (value)
  (or (null value)
      (and (stringp value)
           (every (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page))) value))))

(defun slug-segment-count (slug)
  (1+ (count #\- slug)))

(define-finding-rule missing-summaries (wm :pack :ontology-quality)
  "Ontology entities with no summary, or a blank one."
  (loop for entity in (wm-ontology-entities wm)
        when (blank-string-p (entity-summary entity))
          collect (make-finding* :missing-summary (wm-cluster-id wm) (list (entity-qid entity))
                                 :severity :advisory
                                 :detail (json-object "meta_kind" (vocab-string (entity-meta-kind entity))))))

(define-finding-rule overly-specific-predicates (wm :pack :ontology-quality)
  "Non-pillar predicates used by exactly one live fact whose slug reads like a sentence: a claim that
should be an invariant or typed entity rather than a predicate."
  (loop for predicate being the hash-keys of (wm-facts-by-predicate wm) using (hash-value facts)
        when (and (null (rest facts))
                  (null (pillar-predicate predicate))
                  (>= (slug-segment-count predicate) +sentence-predicate-min-segments+))
          collect (let ((fact (first facts)))
                    (make-finding* :overly-specific-predicate (wm-cluster-id wm) (list (fact-subject fact))
                                   :severity :advisory
                                   :detail (json-object "predicate" predicate "fact_id" (fact-id fact))))))

(defun entity-linked-p (wm qid)
  (or (wm-facts-referencing wm qid)
      (some (lambda (fact) (entity-object-p (fact-object fact))) (wm-facts-about wm qid))
      (some (lambda (info) (or (equal qid (relation-info-domain info)) (equal qid (relation-info-range info))))
            (wm-relations wm))))

(define-finding-rule isolated-entities (wm :pack :ontology-quality)
  "Ontology entities with no entity-valued fact in either direction, in clusters large enough to have
a graph."
  (let ((entities (wm-ontology-entities wm)))
    (when (>= (length entities) +isolation-min-entities+)
      (loop for entity in entities
            for qid = (entity-qid entity)
            unless (entity-linked-p wm qid)
              collect (make-finding* :isolated-entity (wm-cluster-id wm) (list qid)
                                     :severity :advisory
                                     :detail (json-object "meta_kind" (vocab-string (entity-meta-kind entity))))))))

(defun taxonomy-present-p (wm)
  (or (some (lambda (predicate) (wm-facts-with-predicate wm predicate)) +taxonomy-predicates+)
      (some #'schema-card-parent-type-slug (alexandria:hash-table-values (wm-schema-cards wm)))
      (some (lambda (info) (equal "is-a" (wm-first-value wm (relation-info-qid info) "relation-kind")))
            (wm-relations wm))))

(define-finding-rule flat-taxonomy (wm :pack :ontology-quality)
  "A cluster with many concepts and no subsumption at all: no supertype/is-a/subsumes fact, no is-a
relation and no schema card with a parent type."
  (let ((concepts (length (wm-entities-of-meta-kind wm :concept))))
    (when (and (>= concepts +flat-taxonomy-min-concepts+) (not (taxonomy-present-p wm)))
      (list (make-finding* :flat-taxonomy (wm-cluster-id wm) '()
                           :severity :advisory
                           :detail (json-object "concepts" concepts))))))
