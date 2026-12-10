(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(parse-assertions parse-optional-assertions parse-entity-specs parse-untell-specs
            untell-spec untell-spec-fact-id untell-spec-reason
            referenced-qids new-entity-qids check-predicate-constraints
            +design-meta-kinds+ +traceability-predicates+)))

;;; Request helpers shared by guards and primary methods (idempotent on parsed input)

(defun parse-optional-assertions (assertions cluster-id)
  (mapcar (lambda (input) (parse-assertion input cluster-id)) (as-list assertions)))

(defun parse-assertions (assertions cluster-id)
  (let ((parsed (parse-optional-assertions assertions cluster-id)))
    (unless parsed (invalid "facts" "At least one fact is required."))
    parsed))

(defstruct (untell-spec (:copier nil))
  (fact-id "" :type string)
  (reason "" :type string))

(defun parse-untell-spec (input)
  (if (untell-spec-p input)
      input
      (let ((fact-id (check-uuid (input-get input :fact-id) :field "untells.fact_id"))
            (reason (input-get input :reason)))
        (unless (and (stringp reason) (plusp (length (string-trim " " reason))))
          (invalid "untells.reason" "Every untell needs a reason."))
        (make-untell-spec :fact-id fact-id :reason reason))))

(defun parse-untell-specs (untells)
  (let ((specs (mapcar #'parse-untell-spec (as-list untells))))
    (loop for (spec . rest) on specs
          when (find (untell-spec-fact-id spec) rest :key #'untell-spec-fact-id :test #'string=)
            do (invalid "untells" "Fact ~A is listed twice in untells." (untell-spec-fact-id spec)))
    specs))

(defun parse-entity-specs (entities)
  (let ((specs (mapcar #'parse-entity-spec (as-list entities))))
    (loop for (spec . rest) on specs
          when (find (entity-spec-slug spec) rest :key #'entity-spec-slug :test #'string=)
            do (invalid "entities" "Entity ~A is specified twice." (entity-spec-slug spec)))
    specs))

(defstruct (delete-spec (:copier nil))
  (qid "" :type string)
  (on-references :reject :type keyword))

(defun parse-delete-spec (input cluster-id)
  (if (delete-spec-p input)
      input
      (let* ((raw-qid (if (stringp input) input (input-get input :qid)))
             (qid (resolve-ref raw-qid cluster-id :field "deletes.qid"))
             (policy (as-vocab 'on-references-policy
                               (or (unless (stringp input) (input-get input :on-references)) :reject)
                               "deletes.on_references")))
        (unless (string= (qid-cluster-id qid) cluster-id)
          (invalid "deletes.qid" "Entity ~A does not belong to cluster ~A." qid cluster-id))
        (make-delete-spec :qid qid :on-references policy))))

(defun parse-delete-specs (deletes cluster-id)
  (let ((specs (mapcar (lambda (input) (parse-delete-spec input cluster-id)) (as-list deletes))))
    (loop for (spec . rest) on specs
          when (find (delete-spec-qid spec) rest :key #'delete-spec-qid :test #'string=)
            do (invalid "deletes" "Entity ~A is listed twice in deletes." (delete-spec-qid spec)))
    specs))

(defun referenced-qids (assertions)
  "Every subject and entity-object QID of ASSERTIONS, in first-mention order."
  (let ((qids '()))
    (dolist (assertion assertions)
      (pushnew (assertion-subject assertion) qids :test #'string=)
      (alexandria:when-let ((object (object-qid (assertion-object assertion))))
        (pushnew object qids :test #'string=)))
    (nreverse qids)))

(defun new-entity-qids (wm assertions specs)
  "Own-cluster QIDs this tell would create: specified or referenced, with no record yet."
  (let ((cluster-id (wm-cluster-id wm)))
    (remove-duplicates
     (remove-if (lambda (qid) (or (not (own-qid-p wm qid)) (wm-entity wm qid)))
                (append (mapcar (lambda (spec) (make-qid cluster-id (entity-spec-slug spec))) specs)
                        (referenced-qids assertions)))
     :test #'string= :from-end t)))

(defun tell-state (kb cluster)
  (ensure-cluster-state kb (cluster-id cluster)))

;;; Locking and compare-and-swap retries: writes to one cluster are serialized per KB;
;;; a write lost to another KB on the same backend reloads and retries.

(defmethod tell :around ((kb knowledge-base) (cluster cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore assertions agent-id source-ref source-anchor-keys confidence on-conflict entities))
  (call-with-cluster-retries kb (cluster-id cluster) #'call-next-method
                             :retry-on-stale (null expected-version)))

(defmethod untell :around ((kb knowledge-base) (cluster cluster) fact-id &key agent-id reason expected-version)
  (declare (ignore fact-id agent-id reason))
  (call-with-cluster-retries kb (cluster-id cluster) #'call-next-method
                             :retry-on-stale (null expected-version)))

(defmethod mutate :around ((kb knowledge-base) (cluster cluster)
                           &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict))
  (call-with-cluster-retries kb (cluster-id cluster) #'call-next-method
                             :retry-on-stale (null expected-version)))

(defmethod unjustify :around ((kb knowledge-base) (cluster cluster) justification-id
                              &key expected-version agent-id reason)
  (declare (ignore justification-id agent-id reason))
  (call-with-cluster-retries kb (cluster-id cluster) #'call-next-method
                             :retry-on-stale (null expected-version)))

;;; Guards on every cluster

(defun check-object-kind (wm assertion)
  (let ((definition (wm-predicate-def wm (assertion-predicate assertion)))
        (object (assertion-object assertion)))
    (when (and definition (not (absent-object-p object)))
      (ecase (predicate-def-value-kind definition)
        (:entity (unless (entity-object-p object)
                   (invalid "object" "~A takes an entity object, not a literal." (assertion-predicate assertion))))
        (:literal (unless (literal-object-p object)
                    (invalid "object" "~A takes a literal object, not an entity." (assertion-predicate assertion))))))))

(defun effective-entity-type (wm specs qid)
  "Type slug of QID taking into account entity definitions in SPECS from the current write."
  (let* ((spec (and specs (own-qid-p wm qid)
                    (find (qid-slug qid) specs :key #'entity-spec-slug :test #'string=)))
         (entity (wm-entity wm qid)))
    (or (and spec (entity-spec-type spec))
        (and entity (entity-type-slug entity)))))

(defun literal-string-rep (value)
  "Canonical string form of a literal value for allowed_values matching."
  (cond ((stringp value) value)
        ((eq value t) "true")
        ((null value) "false")
        ((json-null-p value) "null")
        ((integerp value) (princ-to-string value))
        (t (json-string value))))

(defun check-predicate-constraints (wm assertions &key specs retracted-fact-ids)
  "Enforce value_kind, literal_datatype, domain_types, range_types, allowed_values, unique, and read_only
constraints declared on predicate-defs."
  (let ((batch-unique (make-hash-table :test 'equal)))
    (dolist (assertion assertions)
      (check-object-kind wm assertion)
      (let* ((subject (assertion-subject assertion))
             (predicate (assertion-predicate assertion))
             (object (assertion-object assertion))
             (definition (wm-predicate-def wm predicate)))
        (when definition
          ;; literal-datatype
          (alexandria:when-let ((dt (predicate-def-literal-datatype definition)))
            (when (literal-object-p object)
              (let ((val (object-literal-value object))
                    (obj-dt (object-literal-datatype object)))
                (when (and obj-dt (not (eq obj-dt dt)))
                  (invalid "object" "~A requires literal datatype ~A, not ~A."
                           predicate (vocab-string dt) (vocab-string obj-dt)))
                (unless (literal-value-matches-datatype-p val dt)
                  (invalid "object" "~A requires a ~A literal, got ~S."
                           predicate (vocab-string dt) val)))))
          ;; domain-types
          (alexandria:when-let ((domain-types (predicate-def-domain-types definition)))
            (alexandria:when-let ((subject-type (effective-entity-type wm specs subject)))
              (unless (intersection (wm-type-ancestors wm subject-type) domain-types :test #'string=)
                (invalid "subject" "~A subject ~A has type ~A, expected one of ~{~A~^, ~}."
                         predicate subject subject-type domain-types))))
          ;; range-types
          (alexandria:when-let ((range-types (predicate-def-range-types definition)))
            (when (entity-object-p object)
              (let* ((target-qid (object-qid object))
                     (target-type (effective-entity-type wm specs target-qid)))
                (when target-type
                  (unless (intersection (wm-type-ancestors wm target-type) range-types :test #'string=)
                    (invalid "object" "~A target ~A has type ~A, expected one of ~{~A~^, ~}."
                             predicate target-qid target-type range-types))))))
          ;; allowed-values
          (alexandria:when-let ((allowed (predicate-def-allowed-values definition)))
            (when (literal-object-p object)
              (unless (member (literal-string-rep (object-literal-value object)) allowed :test #'string=)
                (invalid "object" "~A value ~S is not in allowed_values (~{~A~^, ~})."
                         predicate (object-literal-value object) allowed))))
          ;; unique-p
          (when (and (predicate-def-unique-p definition) (not (absent-object-p object)))
            (let* ((obj-key (object-ref-key object))
                   (existing-conflicts
                     (loop for fact in (wm-facts-with-predicate wm predicate)
                           when (and (not (member (fact-id fact) retracted-fact-ids :test #'string=))
                                     (string= (fact-object-key fact) obj-key)
                                     (string/= (fact-subject fact) subject))
                             collect fact)))
              (when existing-conflicts
                (let ((sorted (sort existing-conflicts #'string< :key #'fact-id)))
                  (error 'uniqueness-violation
                         :predicate predicate
                         :subject subject
                         :existing-subject (fact-subject (first sorted))
                         :existing-fact-ids (mapcar #'fact-id sorted)
                         :message (format nil "~A value is already held by ~A."
                                          predicate (fact-subject (first sorted))))))
              (let* ((ukey (cons predicate obj-key))
                     (batch-owner (gethash ukey batch-unique)))
                (cond ((null batch-owner)
                       (setf (gethash ukey batch-unique) subject))
                      ((string/= batch-owner subject)
                       (error 'uniqueness-violation
                              :predicate predicate
                              :subject subject
                              :existing-subject batch-owner
                              :existing-fact-ids '()
                              :message (format nil "~A value is asserted for both ~A and ~A in one batch."
                                               predicate batch-owner subject)))))))
          ;; read-only-p
          (when (predicate-def-read-only-p definition)
            (let* ((obj-key (object-ref-key object))
                   (existing (remove-if (lambda (f) (member (fact-id f) retracted-fact-ids :test #'string=))
                                        (wm-facts-about wm subject predicate))))
              (when (and existing
                         (not (find obj-key existing :key #'fact-object-key :test #'string=)))
                (invalid "predicate" "~A is read-only and ~A already has a value for it."
                         predicate subject)))))))))

(defun conflicting-fact-ids (wm assertions &key retracted-fact-ids)
  "Alist ((subject . predicate) . fact-ids) of single-valued pairs that ASSERTIONS would give
two distinct values, counting live facts (excluding RETRACTED-FACT-IDS) and the batch itself."
  (let ((values (make-hash-table :test 'equal))
        (conflicts '()))
    (dolist (assertion assertions)
      (let ((subject (assertion-subject assertion))
            (predicate (assertion-predicate assertion)))
        (when (wm-single-valued-p wm predicate)
          (let ((key (cons subject predicate)))
            (unless (nth-value 1 (gethash key values))
              (setf (gethash key values)
                    (loop for fact in (wm-facts-about wm subject predicate)
                          unless (member (fact-id fact) retracted-fact-ids :test #'string=)
                            collect (cons (fact-object-key fact) (fact-id fact)))))
            (push (cons (object-ref-key (assertion-object assertion)) nil) (gethash key values))))))
    (maphash (lambda (key entries)
               (when (rest (remove-duplicates entries :key #'car :test #'string=))
                 (push (cons key (sort (remove nil (mapcar #'cdr entries)) #'string<)) conflicts)))
             values)
    (sort conflicts #'string< :key (lambda (entry) (format nil "~A ~A" (caar entry) (cdar entry))))))

(defmethod tell :before ((kb knowledge-base) (cluster cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore agent-id source-anchor-keys))
  (check-revision-mutable kb cluster)
  (let* ((state (tell-state kb cluster))
         (wm (state-wm state))
         (assertions (parse-assertions assertions (cluster-id cluster)))
         (specs (parse-entity-specs entities)))
    (check-expected-version state expected-version)
    (unless (and (stringp source-ref) (plusp (length (string-trim " " source-ref))))
      (invalid "source_ref" "Every tell needs a source_ref."))
    (unless (or (null confidence) (and (realp confidence) (<= 0 confidence 1)))
      (invalid "confidence" "~S is not within [0, 1]." confidence))
    (check-predicate-constraints wm assertions :specs specs)
    (when (eq (as-vocab 'on-conflict-policy (or on-conflict :dispute) "on_conflict") :reject)
      (alexandria:when-let ((conflict (first (conflicting-fact-ids wm assertions))))
        (destructuring-bind ((subject . predicate) . fact-ids) conflict
          (error 'single-valued-conflict
                 :predicate predicate :subject subject :existing-fact-ids fact-ids
                 :message (format nil "~A already has a different ~A." subject predicate)))))))

(defmethod untell :before ((kb knowledge-base) (cluster cluster) fact-id &key agent-id reason expected-version)
  (declare (ignore agent-id))
  (check-revision-mutable kb cluster)
  (check-expected-version (tell-state kb cluster) expected-version)
  (check-uuid fact-id :field "fact_id")
  (unless (and (stringp reason) (plusp (length (string-trim " " reason))))
    (invalid "reason" "Untell needs a reason.")))

(defmethod mutate :before ((kb knowledge-base) (cluster cluster)
                           &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore agent-id source-anchor-keys))
  (check-revision-mutable kb cluster)
  (let* ((state (tell-state kb cluster))
         (wm (state-wm state))
         (untell-specs (parse-untell-specs untells))
         (entity-specs (parse-entity-specs entities))
         (assertions (parse-optional-assertions facts (cluster-id cluster)))
         (delete-specs (parse-delete-specs deletes (cluster-id cluster)))
         (untell-ids (mapcar #'untell-spec-fact-id untell-specs))
         (delete-retract-ids '()))
    (check-expected-version state expected-version)
    (when (and (null untell-specs) (null entity-specs) (null assertions) (null delete-specs))
      (invalid "mutate" "At least one of untells, entities, facts, or deletes is required."))
    (dolist (spec untell-specs)
      (let* ((fid (untell-spec-fact-id spec))
             (fact (or (wm-fact wm fid)
                       (error 'fact-not-found :id fid
                                              :message (format nil "Fact ~A is not in ~A." fid (cluster-id cluster))))))
        (when (eq (fact-status fact) :retracted)
          (invalid "fact_id" "Fact ~A is already retracted." fid))))
    (dolist (dspec delete-specs)
      (let* ((dqid (delete-spec-qid dspec))
             (policy (delete-spec-on-references dspec))
             (entity (or (gethash dqid (wm-entities wm))
                         (error 'entity-not-found :id dqid
                                                  :message (format nil "Entity ~A does not exist in ~A."
                                                                   dqid (cluster-id cluster))))))
        (when (entity-tombstoned-p entity)
          (invalid "qid" "Entity ~A is already tombstoned." dqid))
        (let* ((live-refs (remove-if (lambda (f) (member (fact-id f) untell-ids :test #'string=))
                                     (sort (remove-duplicates
                                            (append (wm-facts-about wm dqid)
                                                    (wm-facts-referencing wm dqid))
                                            :key #'fact-id :test #'string=)
                                           #'string< :key #'fact-id)))
               (ref-ids (mapcar #'fact-id live-refs))
               (new-refs (some (lambda (a)
                                 (or (string= (assertion-subject a) dqid)
                                     (and (entity-object-p (assertion-object a))
                                          (string= (object-qid (assertion-object a)) dqid))))
                               assertions)))
          (ecase policy
            (:reject
             (when (or ref-ids new-refs)
               (error 'entity-referenced
                      :qid dqid
                      :referencing-fact-ids ref-ids
                      :message (format nil "Entity ~A is referenced by live facts." dqid))))
            (:retract
             (dolist (fid ref-ids)
               (when (wm-persisted-fact-p wm fid)
                 (pushnew fid delete-retract-ids :test #'string=))))))))
    (let ((all-retract-ids (remove-duplicates (append untell-ids delete-retract-ids) :test #'string=)))
      (when assertions
        (unless (and (stringp source-ref) (plusp (length (string-trim " " source-ref))))
          (invalid "source_ref" "Mutate with facts requires a source_ref."))
        (check-predicate-constraints wm assertions :specs entity-specs :retracted-fact-ids all-retract-ids)
        (when (eq (as-vocab 'on-conflict-policy (or on-conflict :dispute) "on_conflict") :reject)
          (alexandria:when-let ((conflict (first (conflicting-fact-ids wm assertions :retracted-fact-ids all-retract-ids))))
            (destructuring-bind ((subject . predicate) . fact-ids) conflict
              (error 'single-valued-conflict
                     :predicate predicate :subject subject :existing-fact-ids fact-ids
                     :message (format nil "~A already has a different ~A." subject predicate)))))))))

(defmethod unjustify :before ((kb knowledge-base) (cluster cluster) justification-id
                              &key expected-version agent-id reason)
  (declare (ignore agent-id))
  (check-revision-mutable kb cluster)
  (check-expected-version (tell-state kb cluster) expected-version)
  (check-uuid justification-id :field "justification_id")
  (unless (and (stringp reason) (plusp (length (string-trim " " reason))))
    (invalid "reason" "Unjustify needs a reason.")))

;;; Layer 3: app-design clusters trace every new entity to the imported synthesis

(alexandria:define-constant +design-meta-kinds+ '(:scenario :component :general) :test #'equal)

(alexandria:define-constant +traceability-predicates+ '("realizes" "tests-invariant") :test #'equal)

(defun design-violation (condition cluster offending control &rest arguments)
  (let ((reason (apply #'format nil control arguments)))
    (error condition :cluster-id (cluster-id cluster) :offending offending :reason reason :message reason)))

(defun new-entity-meta-kind (wm specs qid)
  (let* ((spec (find (qid-slug qid) specs :key #'entity-spec-slug :test #'string=))
         (card (and spec (entity-spec-type spec) (wm-schema-card wm (entity-spec-type spec)))))
    (if card (schema-card-meta-kind card) :general)))

(defun check-app-design-traceability (cluster wm assertions specs)
  (let ((imports (cluster-imported-cluster-ids cluster)))
    (dolist (qid (referenced-qids assertions))
      (unless (own-qid-p wm qid)
        (let ((owner (qid-cluster-id qid)))
          (unless (member owner imports :test #'string=)
            (design-violation 'cross-layer-reference cluster qid
                              "~A is not in an imported synthesis revision (~{~A~^, ~})." qid imports))
          (let ((entity (wm-entity wm qid)))
            (when (or (null entity) (entity-stub-p entity))
              (design-violation 'phantom-import cluster qid
                                "~A does not resolve to a defined entity of ~A." qid owner))))))
    (dolist (qid (new-entity-qids wm assertions specs))
      (let ((meta-kind (new-entity-meta-kind wm specs qid)))
        (unless (member meta-kind +design-meta-kinds+)
          (design-violation 'untraceable-design-entity cluster qid
                            "Design entities are scenarios, components or general, not ~(~A~)." meta-kind)))
      (unless (find-if (lambda (assertion)
                         (and (string= (assertion-subject assertion) qid)
                              (member (assertion-predicate assertion) +traceability-predicates+ :test #'string=)
                              (entity-object-p (assertion-object assertion))
                              (not (own-qid-p wm (object-qid (assertion-object assertion))))))
                       assertions)
        (design-violation 'untraceable-design-entity cluster qid
                          "New design entity ~A needs a realizes or tests-invariant edge to the synthesis in the same tell."
                          qid)))))

(defmethod tell :before ((kb knowledge-base) (cluster app-design-cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict expected-version))
  (let ((wm (state-wm (tell-state kb cluster)))
        (assertions (parse-assertions assertions (cluster-id cluster)))
        (specs (parse-entity-specs entities)))
    (check-app-design-traceability cluster wm assertions specs)))

(defmethod mutate :before ((kb knowledge-base) (cluster app-design-cluster)
                           &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict)
  (declare (ignore expected-version agent-id source-ref source-anchor-keys untells deletes on-conflict))
  (let ((wm (state-wm (tell-state kb cluster)))
        (assertions (parse-optional-assertions facts (cluster-id cluster)))
        (specs (parse-entity-specs entities)))
    (when (or assertions specs)
      (check-app-design-traceability cluster wm assertions specs))))
