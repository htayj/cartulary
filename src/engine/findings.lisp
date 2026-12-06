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
          :active-contradictions (findings-of-kind scoped :single-valued-contradiction)
          :possible-duplicates possible-duplicates)))
