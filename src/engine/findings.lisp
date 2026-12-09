(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(analyze-cluster-contradictions)))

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
  "DERIVE-FINDINGS for CLUSTER, deduplicated and deterministically ordered.
Enriches contradiction findings with LTMS nogood culprit sets when a JTMS is present."
  (let ((findings (normalize-findings (derive-findings kb cluster state))))
    (when (typep state 'cluster-state)
      (enrich-contradiction-findings (state-wm state) (state-jtms state) findings))
    findings))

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

;;; Wave B3: Clausal LTMS contradiction / nogood analyzer bridge

(defun fact-support-antecedents (wm jtms fact-id)
  "Return (values antecedent-ids rule-name) for FACT-ID's active support in JTMS or WM."
  (let ((node (and jtms (cartulary.jtms::find-node jtms fact-id))))
    (if (and node (cartulary.jtms::node-support node))
        (let ((link (cartulary.jtms::node-support node)))
          (values (mapcar #'cartulary.jtms::node-id (cartulary.jtms::link-antecedents link))
                  (cartulary.jtms::link-rule-name link)))
        (let ((just (find-if-not #'justification-disabled-p (gethash fact-id (wm-justifications-by-fact wm)))))
          (if just
              (values (justification-antecedents just) (justification-rule-name just))
              (values nil nil))))))

(defun load-fact-support-into-ltms (ltms wm jtms fact-id visited)
  "Encode FACT-ID and its JTMS support chain back to root premises into LTMS."
  (unless (gethash fact-id visited)
    (setf (gethash fact-id visited) t)
    (multiple-value-bind (ants rule-name) (fact-support-antecedents wm jtms fact-id)
      (let ((fact-ants (remove-if-not (lambda (id) (wm-fact wm id)) ants)))
        (if fact-ants
            (progn
              (cartulary.ltms:add-implication ltms fact-ants fact-id
                                              :rule-name rule-name
                                              :mnemonic (or rule-name (format nil "support:~A" fact-id)))
              (dolist (aid fact-ants)
                (load-fact-support-into-ltms ltms wm jtms aid visited)))
            (cartulary.ltms:assert-true ltms fact-id :premise t))))))

(defun invariant-establishing-fact-ids (wm inv-qid)
  "Live fact IDs in WM that establish effective invariant INV-QID."
  (let ((ids '()))
    (dolist (f (wm-facts-with-predicate wm "inherits-invariant"))
      (when (equal inv-qid (object-qid (fact-object f)))
        (pushnew (fact-id f) ids :test #'string=)))
    (dolist (f (wm-facts-about wm inv-qid "applies-to"))
      (pushnew (fact-id f) ids :test #'string=))
    (sort ids #'string<)))

(defun run-conflict-ltms (wm jtms kind mnemonic subjects predicate conflicting-ids mutex-pairs)
  "Build a focused clausal LTMS for one conflict, propagate, and extract culprits + nogood summary."
  (let ((ltms (cartulary.ltms:make-ltms))
        (visited (make-hash-table :test 'equal)))
    (dolist (fid conflicting-ids)
      (load-fact-support-into-ltms ltms wm jtms fid visited))
    (loop for (a . b) in mutex-pairs
          do (cartulary.ltms:add-clause ltms (list (list :neg a) (list :neg b)) :mnemonic mnemonic))
    (multiple-value-bind (contradictions nogoods) (cartulary.ltms:propagate ltms)
      (declare (ignore nogoods))
      (let* ((culprits
               (sort (remove-duplicates
                      (loop for c in contradictions
                            append (cartulary.ltms:contradiction-culprits c))
                      :test #'string=)
                     #'string<))
             (summary (if contradictions
                          (format nil "Nogood (~A): retract at least one culprit premise in [~{~A~^, ~}]"
                                  mnemonic culprits)
                          (format nil "Conflict (~A) involving [~{~A~^, ~}]"
                                  mnemonic conflicting-ids))))
        (let ((obj (json-object "kind" (vocab-string kind)
                                "mnemonic" mnemonic
                                "subjects" (coerce subjects 'vector)
                                "conflicting_fact_ids" (coerce (sort (copy-list conflicting-ids) #'string<) 'vector)
                                "culprit_fact_ids" (coerce culprits 'vector)
                                "nogood_summary" summary)))
          (when predicate (setf (gethash "predicate" obj) predicate))
          obj)))))

(defun analyze-cluster-contradictions (wm jtms)
  "Extract structured LTMS nogoods & culprit premise sets for single-valued contradictions,
absence contradictions, and unresolved synthesis invariant conflicts in WM/JTMS."
  (let ((results '()))
    ;; 1. Single-valued and absence contradictions
    (maphash
     (lambda (key facts)
       (when (rest facts)
         (let* ((subject (car key))
                (predicate (cdr key))
                (absent (remove-if-not (lambda (f) (absent-object-p (fact-object f))) facts))
                (positive (remove-if (lambda (f) (absent-object-p (fact-object f))) facts)))
           (when (and absent positive)
             (let ((all-ids (mapcar #'fact-id facts))
                   (pairs (loop for a in absent
                                append (loop for p in positive
                                             collect (cons (fact-id a) (fact-id p))))))
               (push (run-conflict-ltms wm jtms :absence-contradiction
                                        (format nil "absence:~A:~A" subject predicate)
                                        (list subject) predicate all-ids pairs)
                     results)))
           (when (and (wm-single-valued-p wm predicate) (rest positive))
             (let ((distinct (remove-duplicates positive :key #'fact-object-key :test #'string=)))
               (when (rest distinct)
                 (let ((pos-ids (mapcar #'fact-id positive))
                       (pairs (loop for (a . rest) on positive
                                    append (loop for b in rest
                                                 unless (string= (fact-object-key a) (fact-object-key b))
                                                   collect (cons (fact-id a) (fact-id b))))))
                   (push (run-conflict-ltms wm jtms :single-valued-contradiction
                                            (format nil "single-valued:~A:~A" subject predicate)
                                            (list subject) predicate pos-ids pairs)
                         results))))))))
     (wm-facts-by-subject-predicate wm))
    ;; 2. Synthesis invariant conflicts (only on synthesis clusters)
    (when (typep (wm-cluster wm) 'synthesis-cluster)
      (let ((fn (find-symbol "INVARIANT-CONFLICTS" '#:cartulary.engine)))
        (when (and fn (fboundp fn))
          (dolist (conflict (funcall fn wm))
            (destructuring-bind (family a b resolution) conflict
              (declare (ignore family))
              (unless resolution
                (let* ((qa (funcall (find-symbol "EFFECTIVE-INVARIANT-QID" '#:cartulary.engine) a))
                       (qb (funcall (find-symbol "EFFECTIVE-INVARIANT-QID" '#:cartulary.engine) b))
                       (fa (invariant-establishing-fact-ids wm qa))
                       (fb (invariant-establishing-fact-ids wm qb))
                       (all-ids (remove-duplicates (append fa fb) :test #'string=))
                       (pairs (loop for x in fa append (loop for y in fb collect (cons x y))))
                       (subjects (sort (list qa qb) #'string<)))
                  (when pairs
                    (push (run-conflict-ltms wm jtms :invariant-conflict
                                             (format nil "invariant-conflict:~A:~A" (first subjects) (second subjects))
                                             subjects nil all-ids pairs)
                          results)))))))))
    (sort results #'string< :key (lambda (o) (gethash "mnemonic" o)))))

(defun enrich-contradiction-findings (wm jtms findings)
  "Attach LTMS culprit_fact_ids and nogood_summary to contradiction finding details."
  (when (some (lambda (f) (member (finding-kind f)
                                  '(:single-valued-contradiction :absence-contradiction :invariant-conflict)))
              findings)
    (let ((nogoods (analyze-cluster-contradictions wm jtms))
          (by-key (make-hash-table :test 'equal)))
      (dolist (ng nogoods)
        (let* ((kind (gethash "kind" ng))
               (subjs (coerce (gethash "subjects" ng) 'list))
               (pred (gethash "predicate" ng))
               (k (list kind subjs pred)))
          (setf (gethash k by-key) ng)))
      (dolist (f findings)
        (when (member (finding-kind f)
                      '(:single-valued-contradiction :absence-contradiction :invariant-conflict))
          (let* ((detail (finding-detail f))
                 (pred (and (hash-table-p detail) (gethash "predicate" detail)))
                 (ng (gethash (list (vocab-string (finding-kind f)) (finding-subjects f) pred) by-key)))
            (when (and ng (hash-table-p detail))
              (setf (gethash "culprit_fact_ids" detail) (gethash "culprit_fact_ids" ng)
                    (gethash "nogood_summary" detail) (gethash "nogood_summary" ng))))))))
  findings)

(defun fact-nogoods (wm jtms fact-id)
  "Return vector of LTMS nogood objects implicating FACT-ID (as conflicting fact or culprit premise)."
  (let ((nogoods (analyze-cluster-contradictions wm jtms))
        (matching '()))
    (dolist (ng nogoods)
      (when (or (find fact-id (gethash "conflicting_fact_ids" ng) :test #'string=)
                (find fact-id (gethash "culprit_fact_ids" ng) :test #'string=))
        (push ng matching)))
    (nreverse matching)))
