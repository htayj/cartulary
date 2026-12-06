(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(register-competency-pack find-competency-pack find-competency-question
            +ui-multiplexer-pack-name+ fact-subgraph-connected-p resolve-competency-question)))

;;; Competency packs: named, global question sets attached to a catalog at creation.

(defvar *competency-packs* (make-hash-table :test 'equal))

(defun register-competency-pack (pack)
  (setf (gethash (competency-pack-name pack) *competency-packs*) pack))

(defun find-competency-pack (name)
  (gethash name *competency-packs*))

(defun find-competency-question (cq-code)
  (loop for pack being the hash-values of *competency-packs*
        thereis (find cq-code (competency-pack-questions pack) :key #'competency-question-cq-code :test #'string=)))

(defparameter +ui-multiplexer-pack-name+ "ui-multiplexer-core")

(defun define-ui-multiplexer-pack ()
  (flet ((question (n code text &rest meta-kinds)
           (make-instance 'competency-question
                          :id (format nil "019a0000-0000-7000-8000-~12,'0D" n) :domain-pack +ui-multiplexer-pack-name+
                          :cq-code code :question-text text :required-meta-kinds meta-kinds)))
    (register-competency-pack
     (make-instance
      'competency-pack
      :name +ui-multiplexer-pack-name+
      :questions
      (list (question 1 "CQ-SPACE" "How is screen geometry divided, what are the leaf nodes, and how are they realized as native windows?"
                      :concept :relation)
            (question 2 "CQ-OCCUPANCY" "What holds content or application state, what is the container-to-content cardinality, and what happens to content shown in no container?"
                      :concept :relation :invariant)
            (question 3 "CQ-VIEW-STATE" "Which facets are per container and which are shared when several containers show the same content?"
                      :concept :invariant)
            (question 4 "CQ-INPUT" "What is the dispatch chain from a raw display event to a command, including swallowed, prefix and unbound chords?"
                      :concept :operation)
            (question 5 "CQ-TYPED-UI" "How does rendered output keep the identity of the typed object it presents across renames?"
                      :concept :invariant)
            (question 6 "CQ-PLACEMENT-HISTORY" "How is a container chosen automatically, and are undo and previous histories per container or global?"
                      :concept :operation)
            (question 7 "CQ-PROCESS-GEOMETRY" "How are subprocesses and PTYs attached, how is (rows, cols) arbitrated across observers, and what are exit and respawn semantics?"
                      :concept :operation :invariant))))))

(define-ui-multiplexer-pack)

(defmethod attach-competency-packs ((kb knowledge-base) (cluster source-catalog-cluster) changeset packs)
  "A new catalog starts with the pillar definitions and one unanswered resolution per pack question."
  (let ((cluster-id (cluster-id cluster))
        (now (now-timestamp)))
    (add-pillar-definitions changeset cluster-id)
    (dolist (name packs)
      (let ((pack (or (find-competency-pack name)
                      (invalid "cq_packs" "Unknown competency pack ~S." name))))
        (ensure-competency-pack (kb-backend kb) pack)
        (dolist (question (competency-pack-questions pack))
          (changeset-upsert changeset (make-instance 'cq-resolution :cluster-id cluster-id
                                                                    :cq-code (competency-question-cq-code question)
                                                                    :status :unanswered :updated-at now)))))))

;;; resolve_competency_question

(defun fact-subgraph-connected-p (facts)
  "True when FACTS, as edges between their subject and entity object, form one connected graph."
  (let ((parent (make-hash-table :test 'equal)))
    (labels ((root (node)
               (let ((up (gethash node parent node)))
                 (if (equal up node) node (setf (gethash node parent) (root up)))))
             (join (a b) (setf (gethash (root a) parent) (root b))))
      (dolist (fact facts)
        (let ((subject (fact-subject fact))
              (object (object-qid (fact-object fact))))
          (root subject)
          (when object (join subject object))))
      (let ((roots (remove-duplicates (mapcar (lambda (fact) (root (fact-subject fact))) facts) :test #'string=)))
        (<= (length roots) 1)))))

(defun subgraph-meta-kinds (wm facts)
  (let ((kinds '()))
    (dolist (fact facts)
      (dolist (qid (list (fact-subject fact) (object-qid (fact-object fact))))
        (alexandria:when-let ((entity (and qid (gethash qid (wm-entities wm)))))
          (unless (entity-stub-p entity)
            (pushnew (entity-meta-kind entity) kinds)))))
    kinds))

(defun resolve-competency-question (kb cluster-id cq-code &key supporting-fact-ids not-supported-rationale
                                                             source-anchor-keys agent-id)
  "Answer CQ-CODE with live SUPPORTING-FACT-IDS that form a connected subgraph covering the question's
required meta-kinds, or mark it :not-supported-in-source with an anchored rationale. An answer that
fails verification changes nothing and reports why. → (:status :connected :missing-meta-kinds)."
  (let ((cluster-id (check-cluster-id cluster-id))
        (fact-ids (remove-duplicates (as-list supporting-fact-ids) :test #'equal))
        (anchor-keys (as-list source-anchor-keys)))
    (when (eq (null fact-ids) (null not-supported-rationale))
      (invalid "supporting_fact_ids" "Give either supporting_fact_ids or not_supported_rationale, not both."))
    (with-cluster-transaction (kb cluster-id state)
      (let* ((cluster (require-source-catalog (state-cluster state)))
             (wm (state-wm state))
             (resolution (or (wm-cq-resolution wm cq-code)
                             (error 'not-found :kind "competency_question" :id cq-code
                                               :message (format nil "~A is not attached to ~A." cq-code cluster-id))))
             (question (find-competency-question cq-code))
             (now (now-timestamp)))
        (check-revision-mutable kb cluster)
        (flet ((commit (status &key fact-ids rationale anchor-keys)
                 (let ((changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                                  :agent-id agent-id)))
                   (changeset-upsert changeset
                                     (make-instance 'cq-resolution :cluster-id cluster-id :cq-code cq-code
                                                                   :status status :supporting-fact-ids fact-ids
                                                                   :rationale rationale :source-anchor-keys anchor-keys
                                                                   :updated-at now))
                   (changeset-insert changeset
                                     (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind :cq-resolved
                                                           :actor agent-id :created-at now
                                                           :payload (json-object "cq_code" cq-code
                                                                                 "status" (vocab-string status))))
                   (commit-to-state kb state changeset))))
          (if not-supported-rationale
              (progn
                (unless (and (stringp not-supported-rationale)
                             (plusp (length (string-trim " " not-supported-rationale))))
                  (invalid "not_supported_rationale" "The rationale must not be empty."))
                (unless anchor-keys
                  (invalid "source_anchor_keys" "An unsupported answer must cite the anchors that show the gap."))
                (dolist (key anchor-keys)
                  (unless (and (stringp key) (wm-anchor wm key))
                    (invalid "source_anchor_keys" "Anchor ~S is not registered in ~A." key cluster-id)))
                (commit :not-supported-in-source :rationale not-supported-rationale :anchor-keys anchor-keys)
                (list :status :not-supported-in-source :connected :false :missing-meta-kinds '()))
              (let* ((facts (mapcar (lambda (id)
                                      (let ((fact (wm-fact wm (check-uuid id :field "supporting_fact_ids"))))
                                        (unless (and fact (live-fact-p fact))
                                          (invalid "supporting_fact_ids" "~A is not a live fact of ~A." id cluster-id))
                                        fact))
                                    fact-ids))
                     (connected (fact-subgraph-connected-p facts))
                     (present (subgraph-meta-kinds wm facts))
                     (missing (and question
                                   (remove-if (lambda (kind) (member kind present))
                                              (competency-question-required-meta-kinds question)))))
                (if (and connected (null missing))
                    (progn (commit :answered :fact-ids (sort (copy-list fact-ids) #'string<))
                           (list :status :answered :connected t :missing-meta-kinds '()))
                    (list :status (cq-resolution-status resolution)
                          :connected (if connected t :false)
                          :missing-meta-kinds missing)))))))))
