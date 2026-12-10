(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(catalog-entity)))

;;; tell into a source catalog: the baseline flow plus typed frontier stubs, anchor coverage
;;; and pillar gaps in the envelope, all in one commit.

(defun type-signature-stubs (changeset wm assertions)
  "Give the stubs this tell spawns (or :general stubs it references) the meta-kind their facet implies."
  (let ((typed (signature-stub-meta-kinds wm assertions)))
    (when typed
      (dolist (record (changeset-inserts changeset))
        (when (and (typep record 'entity) (entity-stub-p record))
          (alexandria:when-let ((meta-kind (cdr (assoc (entity-qid record) typed :test #'string=))))
            (setf (entity-meta-kind record) meta-kind))))
      (loop for (qid . meta-kind) in typed
            for existing = (gethash qid (wm-entities wm))
            when existing
              do (let ((entity (copy-entity-record existing)))
                   (setf (entity-meta-kind entity) meta-kind)
                   (changeset-update changeset :entity-define :qid qid :entity entity))))))

(defun copy-entity-record (entity)
  (json->record 'entity (record->json entity)))

(defun mark-anchors-cataloged (changeset wm anchor-keys defined-subject-p)
  (when defined-subject-p
    (dolist (key anchor-keys)
      (let ((anchor (wm-anchor wm key)))
        (when (and anchor (not (eq (source-anchor-coverage-status anchor) :cataloged)))
          (changeset-update changeset :anchor-coverage :anchor-id (source-anchor-id anchor) :status :cataloged))))))

(defun pillar-envelope-entries (findings subjects)
  "Four-pillar gaps of SUBJECTS as missing_expected_facets envelope entries."
  (loop for finding in (findings-of-kind findings :four-pillar-gap)
        for qid = (first (finding-subjects finding))
        when (member qid subjects :test #'string=)
          collect (json-object "entity" qid
                               "type" (gethash "meta_kind" (finding-detail finding))
                               "predicates" (gethash "facets" (finding-detail finding)))))

(defmethod prepare-write-changeset ((cluster source-catalog-cluster) changeset wm)
  (add-pillar-definitions changeset (cluster-id cluster) wm))

(defmethod tell ((kb knowledge-base) (cluster source-catalog-cluster) assertions
                 &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore on-conflict expected-version))
  (let* ((state (current-state kb cluster))
         (wm (state-wm state))
         (cluster-id (wm-cluster-id wm))
         (assertions (parse-assertions assertions cluster-id))
         (specs (parse-entity-specs entities))
         (anchor-keys (remove-duplicates (as-list source-anchor-keys) :test #'equal))
         (anchor-ids (anchor-ids-for-keys wm anchor-keys))
         (now (now-timestamp))
         (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                    :agent-id agent-id)))
    (prepare-write-changeset cluster changeset wm)
    (multiple-value-bind (created defined) (plan-entities changeset state specs assertions agent-id now)
      (type-signature-stubs changeset wm assertions)
      (let* ((duplicates (possible-duplicates kb cluster-id
                                              (remove-if-not (lambda (entity)
                                                               (member (entity-qid entity) created :test #'string=))
                                                             defined)))
             (fact-ids (plan-facts changeset kb cluster state assertions
                                   :agent-id agent-id :source-ref source-ref :anchor-ids anchor-ids
                                   :confidence confidence :now now))
             (subjects (sort (remove-duplicates (append (referenced-qids assertions) (mapcar #'entity-qid defined))
                                                :test #'string=)
                             #'string<)))
        (mark-anchors-cataloged changeset wm anchor-keys
                                (some (lambda (assertion)
                                        (let ((subject (assertion-subject assertion)))
                                          (or (find subject defined :key #'entity-qid :test #'string=)
                                              (let ((entity (gethash subject (wm-entities wm))))
                                                (and entity (not (entity-stub-p entity)))))))
                                      assertions))
        (changeset-insert changeset (tell-event cluster-id agent-id now fact-ids created source-ref
                                                (1+ (state-version state))))
        (let* ((new-state (commit-to-state kb state changeset))
               (envelope (anti-neglect-envelope (state-findings new-state)
                                                :subjects subjects :possible-duplicates duplicates)))
          (setf (getf envelope :missing-expected-facets)
                (append (getf envelope :missing-expected-facets)
                        (pillar-envelope-entries (state-findings new-state) subjects)))
          (append (list :fact-ids fact-ids
                        :created-entities created
                        :cluster-version (state-version new-state))
                  envelope))))))

;;; catalog_entity

(defun facet-entries (facets)
  "FACETS as an alist (predicate . values), from a JSON object or an alist/plist, sorted by predicate."
  (let ((entries (cond ((hash-table-p facets)
                        (loop for predicate being the hash-keys of facets using (hash-value value)
                              collect (cons predicate value)))
                       ((and (consp facets) (consp (first facets))) (copy-list facets))
                       ((consp facets) (loop for (key value) on facets by #'cddr
                                             collect (cons (if (keywordp key) (string-downcase (symbol-name key)) key)
                                                           value)))
                       (t '()))))
    (mapcar (lambda (entry)
              (cons (check-slug (car entry) :field "facets")
                    (let ((value (cdr entry)))
                      (if (or (and (vectorp value) (not (stringp value))) (consp value))
                          (coerce value 'list)
                          (list value)))))
            (sort entries #'string< :key (lambda (entry) (princ-to-string (car entry)))))))

(defun check-facet-value (predicate value)
  (cond ((null value)
         (invalid "facets" "~A: false and empty values say nothing; leave the facet out." predicate))
        ((and (string= predicate "cardinality")
              (not (member value +relation-cardinalities+ :test #'equal)))
         (invalid "facets" "cardinality must be one of ~{~A~^, ~}, not ~S." +relation-cardinalities+ value))
        ((string= predicate "invariant-family")
         (unless (vocab-or-nil 'invariant-family value)
           (invalid "facets" "~S is not an invariant family (~{~(~A~)~^, ~})." value +invariant-families+)))))

(defun facet-assertions (wm slug facets)
  "Assertions for FACETS, each read through its predicate definition: unknown predicates and
cardinality violations are rejected."
  (loop for (predicate . values) in (facet-entries facets)
        for definition = (or (wm-predicate-def wm predicate)
                             (invalid "facets" "Unknown predicate ~A; define it with define_type first." predicate))
        do (when (and (eq (predicate-def-cardinality definition) :single) (rest values))
             (invalid "facets" "~A is single-valued but got ~D values." predicate (length values)))
        append (loop for value in values
                     do (check-facet-value predicate value)
                     collect (list :subject slug :predicate predicate
                                   :object (ecase (predicate-def-value-kind definition)
                                             (:entity (unless (stringp value)
                                                        (invalid "facets" "~A takes an entity reference, not ~S."
                                                                 predicate value))
                                                      (list :entity value))
                                             (:literal (list :literal value)))))))

(defun relation-assertions (slug relations)
  (mapcar (lambda (relation)
            (list :subject slug
                  :predicate (check-slug (input-get relation :predicate) :field "relations.predicate")
                  :object (list :entity (input-get relation :target))))
          (as-list relations)))

(defun catalog-entity (kb cluster-id &key meta-kind slug canonical-name aliases summary facets relations
                                       source-anchor-keys agent-id)
  "Catalog one pillar entity from FACETS and RELATIONS against SOURCE-ANCHOR-KEYS, in one tell.
→ (:entity :fact-ids :new-frontier-stubs :missing-pillar-facets :remaining-uncataloged-anchors
   :possible-duplicates :cluster-version)."
  (let* ((cluster-id (check-cluster-id cluster-id))
         (meta-kind (as-vocab 'meta-kind meta-kind "meta_kind"))
         (slug (check-slug slug :field "slug"))
         (anchor-keys (as-list source-anchor-keys))
         (qid (make-qid cluster-id slug)))
    (unless (member meta-kind +pillar-meta-kinds+)
      (invalid "meta_kind" "Catalog entities are concepts, relations, invariants or operations, not ~(~A~)." meta-kind))
    (with-cluster-lock (kb cluster-id)
      (let* ((cluster (require-source-catalog (find-cluster kb cluster-id)))
             (state (ensure-pillar-definitions kb (ensure-cluster-state kb cluster-id) :agent-id agent-id))
             (assertions (append (facet-assertions (state-wm state) slug facets)
                                 (relation-assertions slug relations)
                                 (mapcar (lambda (key) (list :subject slug :predicate "anchored-in"
                                                             :object (list :literal key)))
                                         anchor-keys)))
             (result (tell kb cluster assertions
                           :agent-id agent-id
                           :source-ref (format nil "catalog_entity ~{~A~^ ~}" anchor-keys)
                           :source-anchor-keys anchor-keys
                           :entities (list (list :slug slug :canonical-name (or canonical-name slug)
                                                 :aliases (as-list aliases) :summary summary
                                                 :type (pillar-type-slug meta-kind)))))
             (wm (state-wm (ensure-cluster-state kb cluster-id)))
             (entity (gethash qid (wm-entities wm))))
        (list :entity entity
              :fact-ids (getf result :fact-ids)
              :new-frontier-stubs (remove-if-not (lambda (created)
                                                   (let ((record (gethash created (wm-entities wm))))
                                                     (and record (entity-stub-p record))))
                                                 (getf result :created-entities))
              :missing-pillar-facets (pillar-missing-facets wm entity)
              :remaining-uncataloged-anchors (length (uncataloged-anchors wm))
              :possible-duplicates (getf result :possible-duplicates)
              :cluster-version (getf result :cluster-version))))))
