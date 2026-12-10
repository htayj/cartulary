(in-package #:cartulary.core)

(alexandria:define-constant +insert-record-types+
    '(entity fact justification source-anchor alignment synthesis-profile derivation event)
  :test #'equal
  :documentation "Append-only record classes a changeset may insert.")

(alexandria:define-constant +upsert-record-types+
    '(schema-card predicate-def cq-resolution rule)
  :test #'equal
  :documentation "Keyed record classes a changeset may upsert.")

(alexandria:define-constant +update-ops+
    '((:fact-status (:fact-id :status) (:retracted-at :cause))
      (:justification-detail (:justification-id :detail) ())
      (:entity-define (:qid :entity) ())
      (:entity-aliases (:qid :aliases) ())
      (:entity-tombstone (:qid :tombstoned) ())
      (:entity-rename (:old-qid :new-qid :new-slug :aliases) ())
      (:anchor-coverage (:anchor-id :status) (:rationale))
      (:derivation-status (:derivation-id :status) ())
      (:profile-active (:profile-id :active) ())
      (:cluster-gate (:cluster-id :gate-status) ())
      (:rule-delete (:cluster-id :name) ()))
  :test #'equal
  :documentation "The closed list of in-place updates: (op required-keys optional-keys).")

(defclass changeset ()
  ((cluster-id :initarg :cluster-id :reader changeset-cluster-id)
   (expected-version :initarg :expected-version :reader changeset-expected-version)
   (commit-id :initarg :commit-id :initform (make-uuid-v7) :reader changeset-commit-id)
   (agent-id :initarg :agent-id :initform nil :reader changeset-agent-id)
   (created-at :initarg :created-at :initform (now-timestamp) :reader changeset-created-at)
   (cluster-record :initarg :cluster-record :initform nil :accessor changeset-cluster-record)
   (inserts :initform '())
   (upserts :initform '())
   (updates :initform '()))
  (:documentation "One atomic commit against one cluster. EXPECTED-VERSION 0 with a
CLUSTER-RECORD creates the cluster at version 1; otherwise the backend compares and
swaps EXPECTED-VERSION → EXPECTED-VERSION + 1 or signals STALE-CLUSTER-VERSION."))

(defun make-changeset (&key cluster-id expected-version agent-id cluster-record)
  (check-cluster-id cluster-id)
  (unless (and (integerp expected-version) (>= expected-version 0))
    (invalid "expected_version" "~S is not a non-negative integer." expected-version))
  (when (and (zerop expected-version) (null cluster-record))
    (invalid "cluster" "Creating ~A (expected version 0) requires a cluster record." cluster-id))
  (when (and cluster-record (string/= (cluster-id cluster-record) cluster-id))
    (invalid "cluster" "Cluster record ~A does not match changeset cluster ~A."
             (cluster-id cluster-record) cluster-id))
  (make-instance 'changeset :cluster-id cluster-id :expected-version expected-version
                            :agent-id agent-id :cluster-record cluster-record))

(defun changeset-inserts (changeset) (reverse (slot-value changeset 'inserts)))
(defun changeset-upserts (changeset) (reverse (slot-value changeset 'upserts)))
(defun changeset-updates (changeset) (reverse (slot-value changeset 'updates)))

(defun changeset-empty-p (changeset)
  (and (null (changeset-cluster-record changeset))
       (null (slot-value changeset 'inserts))
       (null (slot-value changeset 'upserts))
       (null (slot-value changeset 'updates))))

(defun record-of-types-p (record types)
  (some (lambda (type) (typep record type)) types))

(defun changeset-insert (changeset record)
  (unless (record-of-types-p record +insert-record-types+)
    (invalid "changeset" "~A records cannot be inserted." (type-of record)))
  (push record (slot-value changeset 'inserts))
  record)

(defun changeset-upsert (changeset record)
  (unless (record-of-types-p record +upsert-record-types+)
    (invalid "changeset" "~A records cannot be upserted." (type-of record)))
  (push record (slot-value changeset 'upserts))
  record)

(defun check-update-value (op key value)
  (flet ((vocab (name) (check-vocab name value :field (kebab->snake key))))
    (case key
      (:status (ecase op
                 (:fact-status (vocab 'fact-status))
                 (:anchor-coverage (vocab 'coverage-status))
                 (:derivation-status (vocab 'derivation-status))))
      (:gate-status (vocab 'gate-status))
      ((:fact-id :justification-id :anchor-id :derivation-id :profile-id :cause)
       (check-uuid value :field (kebab->snake key)))
      (:detail (unless (or (null value) (hash-table-p value))
                 (invalid "detail" "~S is not a JSON object or null." value)))
      ((:qid :old-qid :new-qid) (check-qid value :field (kebab->snake key)))
      (:cluster-id (check-cluster-id value))
      ((:name :new-slug) (check-slug value :field (kebab->snake key)))
      ((:tombstoned :active)
       (unless (or (eq value t) (null value))
         (invalid (kebab->snake key) "~S is not a boolean." value)))
      (:entity (unless (typep value 'entity) (invalid "entity" "~S is not an entity." value)))
      (:aliases (unless (and (listp value) (every #'stringp value))
                  (invalid "aliases" "~S is not a list of strings." value)))
      ((:retracted-at :rationale) (unless (stringp value) (invalid (kebab->snake key) "~S is not a string." value))))))

(defun changeset-update (changeset op &rest arguments)
  "Record a closed-list update, e.g. (changeset-update cs :fact-status :fact-id id :status :retracted)."
  (let ((entry (assoc op +update-ops+)))
    (unless entry
      (invalid "update" "~S is not an update op." op))
    (destructuring-bind (required optional) (rest entry)
      (loop for (key value) on arguments by #'cddr
            do (unless (or (member key required) (member key optional))
                 (invalid "update" "~S does not take ~S." op key))
               (when (or value (member key required))
                 (check-update-value op key value)))
      (dolist (key required)
        (unless (get-properties arguments (list key))
          (invalid "update" "~S requires ~S." op key)))
      (push (cons op (copy-list arguments)) (slot-value changeset 'updates))
      op)))

(defun check-entity-rename-bounds (cluster-id old-qid new-qid new-slug)
  "Validate that renaming OLD-QID to NEW-QID/NEW-SLUG stays within CLUSTER-ID."
  (unless (and (string= (qid-cluster-id old-qid) cluster-id)
               (string= (qid-cluster-id new-qid) cluster-id)
               (string= new-qid (make-qid cluster-id new-slug)))
    (invalid "new_slug" "Rename must stay within cluster ~A." cluster-id))
  t)

(defun apply-entity-rename-to-record (record old-qid new-qid &key new-slug aliases)
  "Apply an entity QID rename from OLD-QID to NEW-QID on RECORD (entity, fact, or alignment).
Returns (values updated-record changed-p). Unchanged records are returned as-is."
  (typecase record
    (entity
     (if (string= (entity-qid record) old-qid)
         (values (copy-record-with record
                                   :qid new-qid
                                   :slug (or new-slug (qid-slug new-qid))
                                   :aliases aliases)
                 t)
         (values record nil)))
    (fact
     (let ((s-hit (string= (fact-subject record) old-qid))
           (o-hit (and (entity-object-p (fact-object record))
                       (string= (object-qid (fact-object record)) old-qid))))
       (if (or s-hit o-hit)
           (let ((copy (copy-record record)))
             (when s-hit (setf (fact-subject copy) (copy-seq new-qid)))
             (when o-hit (setf (fact-object copy) (make-entity-object (copy-seq new-qid))))
             (values copy t))
           (values record nil))))
    (alignment
     (let ((l-hit (string= (alignment-left-qid record) old-qid))
           (r-hit (string= (alignment-right-qid record) old-qid))
           (d-hit (member old-qid (alignment-distinguishing-invariant-qids record) :test #'string=)))
       (if (or l-hit r-hit d-hit)
           (let ((copy (copy-record record)))
             (when l-hit (setf (alignment-left-qid copy) (copy-seq new-qid)))
             (when r-hit (setf (alignment-right-qid copy) (copy-seq new-qid)))
             (when d-hit
               (setf (alignment-distinguishing-invariant-qids copy)
                     (mapcar (lambda (q) (if (string= q old-qid) (copy-seq new-qid) q))
                             (alignment-distinguishing-invariant-qids copy))))
             (values copy t))
           (values record nil))))
    (t (values record nil))))
