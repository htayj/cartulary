(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(parse-assertions parse-entity-specs referenced-qids new-entity-qids
            +design-meta-kinds+ +traceability-predicates+)))

;;; Request helpers shared by guards and primary methods (idempotent on parsed input)

(defun parse-assertions (assertions cluster-id)
  (let ((parsed (mapcar (lambda (input) (parse-assertion input cluster-id)) (as-list assertions))))
    (unless parsed (invalid "facts" "At least one fact is required."))
    parsed))

(defun parse-entity-specs (entities)
  (let ((specs (mapcar #'parse-entity-spec (as-list entities))))
    (loop for (spec . rest) on specs
          when (find (entity-spec-slug spec) rest :key #'entity-spec-slug :test #'string=)
            do (invalid "entities" "Entity ~A is specified twice." (entity-spec-slug spec)))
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

(defmethod tell :around ((kb knowledge-base) (cluster cluster) assertions &key agent-id source-ref source-anchor-keys confidence on-conflict entities)
  (declare (ignore assertions agent-id source-ref source-anchor-keys confidence on-conflict entities))
  (call-with-cluster-retries kb (cluster-id cluster) #'call-next-method))

(defmethod untell :around ((kb knowledge-base) (cluster cluster) fact-id &key agent-id reason)
  (declare (ignore fact-id agent-id reason))
  (call-with-cluster-retries kb (cluster-id cluster) #'call-next-method))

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

(defun conflicting-fact-ids (wm assertions)
  "Alist ((subject . predicate) . fact-ids) of single-valued pairs that ASSERTIONS would give
two distinct values, counting live facts and the batch itself."
  (let ((values (make-hash-table :test 'equal))
        (conflicts '()))
    (dolist (assertion assertions)
      (let ((subject (assertion-subject assertion))
            (predicate (assertion-predicate assertion)))
        (when (wm-single-valued-p wm predicate)
          (let ((key (cons subject predicate)))
            (unless (nth-value 1 (gethash key values))
              (setf (gethash key values)
                    (mapcar (lambda (fact) (cons (fact-object-key fact) (fact-id fact)))
                            (wm-facts-about wm subject predicate))))
            (push (cons (object-ref-key (assertion-object assertion)) nil) (gethash key values))))))
    (maphash (lambda (key entries)
               (when (rest (remove-duplicates entries :key #'car :test #'string=))
                 (push (cons key (sort (remove nil (mapcar #'cdr entries)) #'string<)) conflicts)))
             values)
    (sort conflicts #'string< :key (lambda (entry) (format nil "~A ~A" (caar entry) (cdar entry))))))

(defmethod tell :before ((kb knowledge-base) (cluster cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities)
  (declare (ignore agent-id source-anchor-keys))
  (check-revision-mutable kb cluster)
  (let* ((wm (state-wm (tell-state kb cluster)))
         (assertions (parse-assertions assertions (cluster-id cluster))))
    (parse-entity-specs entities)
    (unless (and (stringp source-ref) (plusp (length (string-trim " " source-ref))))
      (invalid "source_ref" "Every tell needs a source_ref."))
    (unless (or (null confidence) (and (realp confidence) (<= 0 confidence 1)))
      (invalid "confidence" "~S is not within [0, 1]." confidence))
    (dolist (assertion assertions)
      (check-object-kind wm assertion))
    (when (eq (as-vocab 'on-conflict-policy (or on-conflict :dispute) "on_conflict") :reject)
      (alexandria:when-let ((conflict (first (conflicting-fact-ids wm assertions))))
        (destructuring-bind ((subject . predicate) . fact-ids) conflict
          (error 'single-valued-conflict
                 :predicate predicate :subject subject :existing-fact-ids fact-ids
                 :message (format nil "~A already has a different ~A." subject predicate)))))))

(defmethod untell :before ((kb knowledge-base) (cluster cluster) fact-id &key agent-id reason)
  (declare (ignore agent-id))
  (check-revision-mutable kb cluster)
  (check-uuid fact-id :field "fact_id")
  (unless (and (stringp reason) (plusp (length (string-trim " " reason))))
    (invalid "reason" "Untell needs a reason.")))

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

(defmethod tell :before ((kb knowledge-base) (cluster app-design-cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities)
  (declare (ignore agent-id source-ref source-anchor-keys confidence on-conflict))
  (let* ((wm (state-wm (tell-state kb cluster)))
         (assertions (parse-assertions assertions (cluster-id cluster)))
         (specs (parse-entity-specs entities))
         (imports (cluster-imported-cluster-ids cluster)))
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
