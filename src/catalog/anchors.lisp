(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+forbidden-catalog-predicates+ check-catalog-anchors check-catalog-assertions require-source-catalog
            seed-source-anchors mark-anchor-out-of-scope)))

(alexandria:define-constant +forbidden-catalog-predicates+
    '("proposed-feature" "spike-plan" "ui-mockup" "milestone" "derives-from" "derived-from"
      "realizes" "tests-invariant")
  :test #'equal
  :documentation "Prescriptive or cross-layer predicates: a catalog describes what a source system is.")

(defun require-source-catalog (cluster)
  (unless (source-catalog-cluster-p cluster)
    (invalid "cluster" "~A is a ~(~A~) cluster, not a source catalog." (cluster-id cluster) (cluster-layer-kind cluster)))
  cluster)

(defun require-anchorable-cluster (cluster)
  (unless (typep cluster '(or general-cluster source-catalog-cluster app-design-cluster))
    (invalid "cluster" "~A is a ~(~A~) cluster and does not support source anchors."
             (cluster-id cluster) (cluster-layer-kind cluster)))
  cluster)

;;; Layer 1 guards

(defun check-catalog-anchors (cluster wm source-anchor-keys)
  (when (null source-anchor-keys)
    (design-violation 'missing-source-anchor cluster nil
                      "Catalog facts must cite at least one registered source anchor."))
  (dolist (key source-anchor-keys)
    (unless (and (stringp key) (wm-anchor wm key))
      (design-violation 'missing-source-anchor cluster key
                        "Anchor ~S is not registered in ~A; seed it first." key (cluster-id cluster)))))

(defun check-catalog-assertions (cluster wm assertions)
  "Catalog facts describe rather than prescribe, and stay inside their own cluster: relating
systems is the job of Layer 2 alignments."
  (dolist (assertion assertions)
    (when (member (assertion-predicate assertion) +forbidden-catalog-predicates+ :test #'string=)
      (design-violation 'forbidden-predicate cluster (assertion-predicate assertion)
                        "~A is prescriptive; source catalogs only describe the source system."
                        (assertion-predicate assertion))))
  (dolist (qid (referenced-qids assertions))
    (unless (own-qid-p wm qid)
      (design-violation 'cross-layer-reference cluster qid
                        "~A belongs to another cluster; relate systems with alignments in a synthesis cluster."
                        qid))))

(defmethod tell :before ((kb knowledge-base) (cluster source-catalog-cluster) assertions
                         &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version)
  (declare (ignore source-ref confidence on-conflict entities))
  (let ((state (tell-state kb cluster)))
    (check-expected-version state expected-version)
    (let ((wm (state-wm (ensure-pillar-definitions kb state :agent-id agent-id))))
      (check-catalog-anchors cluster wm (as-list source-anchor-keys))
      (check-catalog-assertions cluster wm (parse-assertions assertions (cluster-id cluster))))))

(defmethod mutate :before ((kb knowledge-base) (cluster source-catalog-cluster)
                           &key expected-version agent-id source-ref source-anchor-keys untells entities facts on-conflict)
  (declare (ignore source-ref untells entities on-conflict))
  (let ((assertions (parse-optional-assertions facts (cluster-id cluster))))
    (when assertions
      (let ((state (tell-state kb cluster)))
        (check-expected-version state expected-version)
        (let ((wm (state-wm (ensure-pillar-definitions kb state :agent-id agent-id))))
          (check-catalog-anchors cluster wm (as-list source-anchor-keys))
          (check-catalog-assertions cluster wm assertions))))))

;;; seed_source_anchors

(defun parse-anchor-spec (input cluster-id)
  (flet ((text (key field)
           (let ((value (input-get input key)))
             (unless (and (stringp value) (plusp (length (string-trim " " value))))
               (invalid field "~S is not a non-empty string." value))
             value)))
    (make-instance 'source-anchor :id (make-uuid-v7) :cluster-id cluster-id
                                  :anchor-key (text :anchor-key "anchors.anchor_key")
                                  :kind (as-vocab 'anchor-kind (input-get input :kind) "anchors.kind")
                                  :locator (text :locator "anchors.locator")
                                  :title (input-get input :title))))

(defun seed-source-anchors (kb cluster-id anchors &key agent-id)
  "Register ANCHORS as :uncataloged; keys already present are skipped.
→ (:inserted :already-present :total-uncataloged)."
  (let ((cluster-id (check-cluster-id cluster-id)))
    (with-cluster-transaction (kb cluster-id state)
      (require-anchorable-cluster (state-cluster state))
      (check-revision-mutable kb (state-cluster state))
      (let* ((wm (state-wm state))
             (seen (make-hash-table :test 'equal))
             (inserted '())
             (already 0))
        (dolist (anchor (mapcar (lambda (input) (parse-anchor-spec input cluster-id)) (as-list anchors)))
          (let ((key (source-anchor-anchor-key anchor)))
            (if (or (wm-anchor wm key) (gethash key seen))
                (incf already)
                (progn (setf (gethash key seen) t)
                       (push anchor inserted)))))
        (setf inserted (nreverse inserted))
        (let ((new-state
                (if (null inserted)
                    state
                    (let ((changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                                     :agent-id agent-id))
                          (now (now-timestamp)))
                      (dolist (anchor inserted) (changeset-insert changeset anchor))
                      (changeset-insert changeset
                                        (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id
                                                              :kind :anchors-seeded :actor agent-id :created-at now
                                                              :payload (json-object "inserted" (length inserted)
                                                                                    "already_present" already)))
                      (commit-to-state kb state changeset)))))
          (list :inserted (length inserted)
                :already-present already
                :total-uncataloged (length (uncataloged-anchors (state-wm new-state)))))))))

;;; mark_anchor_out_of_scope

(defun mark-anchor-out-of-scope (kb cluster-id anchor-keys rationale &key agent-id)
  "Record ANCHOR-KEYS as deliberately not cataloged, with RATIONALE, on the review feed.
→ (:updated :remaining-uncataloged)."
  (let ((cluster-id (check-cluster-id cluster-id))
        (anchor-keys (remove-duplicates (as-list anchor-keys) :test #'equal)))
    (unless anchor-keys (invalid "anchor_keys" "At least one anchor key is required."))
    (unless (and (stringp rationale) (>= (length (string-trim " " rationale)) 20))
      (invalid "rationale" "An out-of-scope rationale needs at least 20 characters."))
    (with-cluster-transaction (kb cluster-id state)
      (require-anchorable-cluster (state-cluster state))
      (check-revision-mutable kb (state-cluster state))
      (let* ((wm (state-wm state))
             (anchors (mapcar (lambda (key)
                                (or (and (stringp key) (wm-anchor wm key))
                                    (invalid "anchor_keys" "Anchor ~S is not registered in ~A." key cluster-id)))
                              anchor-keys))
             (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                        :agent-id agent-id))
             (now (now-timestamp)))
        (dolist (anchor anchors)
          (changeset-update changeset :anchor-coverage :anchor-id (source-anchor-id anchor)
                                                       :status :out-of-scope :rationale rationale))
        (changeset-insert changeset
                          (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind :anchor-scoped
                                                :actor agent-id :created-at now
                                                :payload (json-object "anchor_keys" (coerce anchor-keys 'vector)
                                                                      "rationale" rationale)))
        (let ((new-state (commit-to-state kb state changeset)))
          (list :updated (count :out-of-scope anchors :key #'source-anchor-coverage-status :test-not #'eq)
                :remaining-uncataloged (length (uncataloged-anchors (state-wm new-state)))))))))
