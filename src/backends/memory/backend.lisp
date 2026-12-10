(defpackage #:cartulary.memory
  (:use #:cl #:cartulary.core)
  (:export #:memory-backend #:make-memory-backend #:memory-backend-open-p
           #:list-competency-questions #:entity-vector-text-hashes
           #:+embedding-dimension+))

(in-package #:cartulary.memory)

(defconstant +embedding-dimension+ 384)

(declaim (ftype function copy-value copy-record record-cluster-id record-table-name pack-vector-rows))

(defstruct (cluster-store (:conc-name cs-))
  (cluster nil)
  (tables (make-hash-table :test 'eq))
  (anchor-ids (make-hash-table :test 'equal)))

(defclass memory-backend (storage-backend)
  ((lock :initform (sb-thread:make-mutex :name "memory-backend") :reader backend-lock)
   (clusters :initform (make-hash-table :test 'equal) :reader backend-clusters)
   (events :initform (make-hash-table :test 'equal) :reader backend-events)
   (questions :initform (make-hash-table :test 'equal) :reader backend-questions)
   (vectors :initform (make-hash-table :test 'equal) :reader backend-vectors)
   (open-p :initform nil :accessor memory-backend-open-p))
  (:documentation "Reference, thread-safe, in-process STORAGE-BACKEND. Every read returns copies; every
commit is all-or-nothing under one lock."))

(defun make-memory-backend ()
  (make-instance 'memory-backend))

(defmacro with-backend-lock ((backend) &body body)
  `(sb-thread:with-recursive-lock ((backend-lock ,backend))
     ,@body))

(defun sort-by-key (records)
  (sort records #'string< :key #'record-sort-key))

(defun cluster-table (store class-name)
  (or (gethash class-name (cs-tables store))
      (setf (gethash class-name (cs-tables store)) (make-hash-table :test 'equal))))

;;; Lifecycle

(defmethod backend-open ((backend memory-backend))
  (with-backend-lock (backend)
    (setf (memory-backend-open-p backend) t))
  backend)

(defmethod backend-close ((backend memory-backend))
  (with-backend-lock (backend)
    (setf (memory-backend-open-p backend) nil))
  backend)

(defmethod backend-reset ((backend memory-backend))
  (with-backend-lock (backend)
    (clrhash (backend-clusters backend))
    (clrhash (backend-events backend))
    (clrhash (backend-questions backend))
    (clrhash (backend-vectors backend)))
  backend)

;;; Reads

(defun find-store (backend cluster-id)
  (or (gethash cluster-id (backend-clusters backend))
      (error 'cluster-not-found :id cluster-id
                                :message (format nil "Cluster ~A does not exist." cluster-id))))

(defmethod list-cluster-records ((backend memory-backend) &key layer)
  (when layer (check-vocab 'layer-kind layer :field "layer"))
  (with-backend-lock (backend)
    (sort-by-key
     (loop for store being the hash-values of (backend-clusters backend)
           for cluster = (cs-cluster store)
           when (or (null layer) (eq layer (cluster-layer-kind cluster)))
             collect (copy-record cluster)))))

(defmethod load-cluster-snapshot ((backend memory-backend) cluster-id &key (include-justifications t))
  (with-backend-lock (backend)
    (let ((store (find-store backend cluster-id)))
      (apply #'make-cluster-snapshot
             :cluster (copy-record (cs-cluster store))
             (loop for (class-name . slot) in +snapshot-record-slots+
                   unless (and (not include-justifications) (eq class-name 'justification))
                     append (list (alexandria:make-keyword slot)
                                  (sort-by-key
                                   (loop for record being the hash-values
                                           of (cluster-table store class-name)
                                         collect (copy-record record)))))))))

;;; Commit

(defstruct (txn (:constructor make-txn ())) (undo '()))

(defun txn-rollback (txn)
  (dolist (undo (txn-undo txn))
    (funcall undo))
  (setf (txn-undo txn) '()))

(defun txn-put (txn table key value)
  (multiple-value-bind (old present) (gethash key table)
    (push (if present
              (lambda () (setf (gethash key table) old))
              (lambda () (remhash key table)))
          (txn-undo txn)))
  (setf (gethash key table) value))

(defun txn-rem (txn table key)
  (multiple-value-bind (old present) (gethash key table)
    (when present
      (push (lambda () (setf (gethash key table) old)) (txn-undo txn))
      (remhash key table)
      t)))

(defun backend-failure (control &rest arguments)
  (error 'backend-error :backend "memory" :cause (apply #'format nil control arguments)
                        :message (apply #'format nil control arguments)))

(defun check-record-cluster (record cluster-id)
  (let ((owner (record-cluster-id record)))
    (when (and owner (string/= owner cluster-id))
      (invalid "cluster" "~A belongs to ~A, not ~A."
               (record-wire-name record) owner cluster-id))))

(defun apply-cluster-record (txn store record commit-id)
  (let ((existing (cs-cluster store)))
    (when (and existing (not (eq (class-of existing) (class-of record))))
      (invalid "layer_kind" "The layer kind of ~A cannot change." (cluster-id existing)))
    (let ((merged (copy-record record)))
      (when existing
        (setf (cluster-created-at merged) (cluster-created-at existing)))
      (setf (cluster-version merged) (if existing (cluster-version existing) 0)
            (cluster-last-commit merged) commit-id)
      (let ((old existing))
        (push (lambda () (setf (cs-cluster store) old)) (txn-undo txn)))
      (setf (cs-cluster store) merged))))

(defun apply-insert (txn backend store record)
  (let ((record (copy-record record)))
    (if (typep record 'event)
        (let ((key (event-id record)))
          (when (nth-value 1 (gethash key (backend-events backend)))
            (backend-failure "Event ~A already exists." key))
          (txn-put txn (backend-events backend) key record))
        (let* ((table (cluster-table store (record-table-name record)))
               (key (record-sort-key record)))
          (when (nth-value 1 (gethash key table))
            (backend-failure "~A ~A already exists." (record-wire-name record) key))
          (when (typep record 'source-anchor)
            (let ((ids (cs-anchor-ids store)) (id (source-anchor-id record)))
              (when (nth-value 1 (gethash id ids))
                (backend-failure "source-anchor id ~A already exists." id))
              (txn-put txn ids id key)))
          (txn-put txn table key record)))))

(defun apply-upsert (txn store record)
  (txn-put txn (cluster-table store (record-table-name record))
           (record-sort-key record) (copy-record record)))

(defun require-record (store class-name key condition)
  (let* ((table (cluster-table store class-name))
         (lookup-key (if (eq class-name 'source-anchor)
                         (gethash key (cs-anchor-ids store))
                         key)))
    (or (and lookup-key (gethash lookup-key table))
        (error condition :id key :message (format nil "~(~A~) ~A does not exist." class-name key)))))

(defun replace-record (txn store old new)
  (let ((table (cluster-table store (record-table-name old)))
        (key (record-sort-key old)))
    (txn-put txn table key new)))

(defun modified (record &rest slot-values)
  (let ((copy (copy-record record)))
    (loop for (slot value) on slot-values by #'cddr
          do (setf (slot-value copy (find-symbol (symbol-name slot) '#:cartulary.core))
                   (copy-value value)))
    copy))

(defun apply-update (backend txn store cluster-id update)
  (destructuring-bind (op &rest args) update
    (flet ((arg (key) (getf args key)))
      (ecase op
        (:fact-status
         (let ((fact (require-record store 'fact (arg :fact-id) 'fact-not-found)))
           (replace-record txn store fact
                           (modified fact 'status (arg :status)
                                          'retracted-at (arg :retracted-at)
                                          'retraction-cause (arg :cause)))))
        (:justification-detail
         (let ((justification (require-record store 'justification (arg :justification-id) 'not-found)))
           (replace-record txn store justification
                           (modified justification 'detail (arg :detail)))))
        (:entity-define
         (let* ((entity (require-record store 'entity (arg :qid) 'entity-not-found))
                (new (arg :entity)))
           (unless (and (string= (entity-qid new) (entity-qid entity)))
             (invalid "qid" "Defining ~A cannot change its QID to ~A." (entity-qid entity) (entity-qid new)))
           (replace-record txn store entity (copy-record new))))
        (:entity-aliases
         (let ((entity (require-record store 'entity (arg :qid) 'entity-not-found)))
           (replace-record txn store entity (modified entity 'aliases (arg :aliases)))))
        (:entity-tombstone
         (let ((entity (require-record store 'entity (arg :qid) 'entity-not-found)))
           (replace-record txn store entity (modified entity 'tombstoned-p (and (arg :tombstoned) t)))))
        (:entity-rename
         (let* ((old-qid (arg :old-qid))
                (new-qid (arg :new-qid))
                (new-slug (arg :new-slug))
                (aliases (arg :aliases))
                (ent-table (cluster-table store 'entity))
                (entity (require-record store 'entity old-qid 'entity-not-found)))
           (unless (and (string= (qid-cluster-id old-qid) cluster-id)
                        (string= (qid-cluster-id new-qid) cluster-id)
                        (string= new-qid (make-qid cluster-id new-slug)))
             (invalid "new_slug" "Rename must stay within cluster ~A." cluster-id))
           (when (nth-value 1 (gethash new-qid ent-table))
             (error 'duplicate-entity :field "new_slug" :existing-qid new-qid
                                      :message (format nil "Entity ~A already exists." new-qid)))
           ;; Drop stale entity vectors for OLD-QID across all models in this cluster.
           (maphash (lambda (vkey vtable)
                      (when (and (consp vkey) (string= (first vkey) cluster-id))
                        (txn-rem txn vtable old-qid)))
                    (backend-vectors backend))
           (let ((renamed (make-entity :cluster-id cluster-id :slug new-slug
                                       :canonical-name (copy-value (entity-canonical-name entity))
                                       :aliases (copy-value aliases)
                                       :summary (copy-value (entity-summary entity))
                                       :type-slug (copy-value (entity-type-slug entity))
                                       :meta-kind (entity-meta-kind entity)
                                       :stub-p (entity-stub-p entity)
                                       :tombstoned-p (entity-tombstoned-p entity)
                                       :created-by (copy-value (entity-created-by entity))
                                       :created-at (copy-value (entity-created-at entity)))))
             (txn-rem txn ent-table old-qid)
             (txn-put txn ent-table new-qid renamed))
           (let ((fact-table (cluster-table store 'fact)))
             (dolist (fact (alexandria:hash-table-values fact-table))
               (let ((subj-hit (string= (fact-subject fact) old-qid))
                     (obj-hit (and (entity-object-p (fact-object fact))
                                   (string= (object-qid (fact-object fact)) old-qid))))
                 (when (or subj-hit obj-hit)
                   (let ((copy (copy-record fact)))
                     (when subj-hit (setf (fact-subject copy) (copy-seq new-qid)))
                     (when obj-hit (setf (fact-object copy) (make-entity-object (copy-seq new-qid))))
                     (txn-put txn fact-table (fact-id copy) copy))))))
           (let ((align-table (cluster-table store 'alignment)))
             (dolist (al (alexandria:hash-table-values align-table))
               (let ((l-hit (string= (alignment-left-qid al) old-qid))
                     (r-hit (string= (alignment-right-qid al) old-qid))
                     (d-hit (member old-qid (alignment-distinguishing-invariant-qids al) :test #'string=)))
                 (when (or l-hit r-hit d-hit)
                   (let ((copy (copy-record al)))
                     (when l-hit (setf (alignment-left-qid copy) (copy-seq new-qid)))
                     (when r-hit (setf (alignment-right-qid copy) (copy-seq new-qid)))
                     (when d-hit
                       (setf (alignment-distinguishing-invariant-qids copy)
                             (mapcar (lambda (q) (if (string= q old-qid) (copy-seq new-qid) q))
                                     (alignment-distinguishing-invariant-qids copy))))
                     (txn-put txn align-table (alignment-id copy) copy))))))))
        (:anchor-coverage
         (let ((anchor (require-record store 'source-anchor (arg :anchor-id) 'not-found)))
           (replace-record txn store anchor
                           (if (getf args :rationale)
                               (modified anchor 'coverage-status (arg :status)
                                                'scope-rationale (arg :rationale))
                               (modified anchor 'coverage-status (arg :status))))))
        (:derivation-status
         (let ((derivation (require-record store 'derivation (arg :derivation-id) 'not-found)))
           (replace-record txn store derivation (modified derivation 'status (arg :status)))))
        (:profile-active
         (let ((profile (require-record store 'synthesis-profile (arg :profile-id) 'not-found)))
           (replace-record txn store profile (modified profile 'active-p (and (arg :active) t)))))
        (:cluster-gate
         (unless (string= (arg :cluster-id) cluster-id)
           (invalid "cluster" "Gate update for ~A inside a changeset for ~A." (arg :cluster-id) cluster-id))
         (let ((old (cs-cluster store)))
           (push (lambda () (setf (cs-cluster store) old)) (txn-undo txn))
           (setf (cs-cluster store) (modified old 'gate-status (arg :gate-status)))))
        (:rule-delete
         (unless (string= (arg :cluster-id) cluster-id)
           (invalid "cluster" "Rule delete for ~A inside a changeset for ~A." (arg :cluster-id) cluster-id))
         (let ((table (cluster-table store 'rule))
               (key (format nil "~A ~A" cluster-id (arg :name))))
           (unless (txn-rem txn table key)
             (error 'not-found :kind "rule" :id (arg :name)
                               :message (format nil "Rule ~A does not exist in ~A." (arg :name) cluster-id)))))))))

(defun check-justification-targets (store)
  (let ((facts (cluster-table store 'fact)))
    (loop for justification being the hash-values of (cluster-table store 'justification)
          do (unless (nth-value 1 (gethash (justification-fact-id justification) facts))
               (backend-failure "Justification ~A references missing fact ~A."
                                (justification-id justification) (justification-fact-id justification))))))

(defun apply-changeset (backend txn changeset store)
  (let ((cluster-id (changeset-cluster-id changeset)))
    (when (changeset-cluster-record changeset)
      (apply-cluster-record txn store (changeset-cluster-record changeset)
                            (changeset-commit-id changeset)))
    (dolist (record (changeset-inserts changeset))
      (check-record-cluster record cluster-id)
      (apply-insert txn backend store record))
    (dolist (record (changeset-upserts changeset))
      (check-record-cluster record cluster-id)
      (apply-upsert txn store record))
    (dolist (update (changeset-updates changeset))
      (apply-update backend txn store cluster-id update))
    (check-justification-targets store)))

(defmethod commit-changeset ((backend memory-backend) changeset)
  (let ((cluster-id (changeset-cluster-id changeset))
        (expected (changeset-expected-version changeset))
        (txn (make-txn))
        (committed nil))
    (with-backend-lock (backend)
      (let* ((existing (gethash cluster-id (backend-clusters backend)))
             (actual (if existing (cluster-version (cs-cluster existing)) 0)))
        (unless (= expected actual)
          (error 'stale-cluster-version
                 :expected expected :actual actual
                 :message (format nil "~A is at version ~D, not ~D." cluster-id actual expected)))
        (let ((store (or existing (make-cluster-store))))
          (unwind-protect
               (progn
                 (when (null existing)
                   (setf (gethash cluster-id (backend-clusters backend)) store)
                   (push (lambda () (remhash cluster-id (backend-clusters backend))) (txn-undo txn)))
                 (apply-changeset backend txn changeset store)
                 (let ((cluster (cs-cluster store)))
                   (setf (cluster-version cluster) (1+ actual)
                         (cluster-last-commit cluster) (changeset-commit-id changeset)))
                 (setf committed t)
                 (1+ actual))
            (unless committed (txn-rollback txn))))))))

(defmethod replace-cluster-snapshot ((backend memory-backend) cluster-id snapshot &key (if-exists :error))
  (check-cluster-id cluster-id)
  (check-vocab 'import-if-exists if-exists :field "if_exists")
  (let ((cluster (copy-record (snapshot-cluster snapshot))))
    (unless (string= (cluster-id cluster) cluster-id)
      (invalid "cluster" "Snapshot cluster ~A does not match target cluster ~A."
               (cluster-id cluster) cluster-id))
    (when (zerop (cluster-version cluster))
      (setf (cluster-version cluster) 1))
    (with-backend-lock (backend)
      (when (and (eq if-exists :error) (gethash cluster-id (backend-clusters backend)))
        (invalid "cluster" "Cluster ~A already exists." cluster-id))
      (let ((store (make-cluster-store :cluster cluster)))
        (loop for (class-name . slot) in +snapshot-record-slots+
              do (dolist (record (slot-value snapshot slot))
                   (check-record-cluster record cluster-id)
                   (let ((copy (copy-record record))
                         (table (cluster-table store class-name))
                         (key (record-sort-key record)))
                     (when (typep copy 'source-anchor)
                       (setf (gethash (source-anchor-id copy) (cs-anchor-ids store)) key))
                     (setf (gethash key table) copy))))
        (check-justification-targets store)
        ;; Drop stale entity vectors for this cluster
        (dolist (key (alexandria:hash-table-keys (backend-vectors backend)))
          (when (and (consp key) (string= (first key) cluster-id))
            (remhash key (backend-vectors backend))))
        (setf (gethash cluster-id (backend-clusters backend)) store)
        (cluster-version cluster)))))

;;; Competency packs

(defmethod ensure-competency-pack ((backend memory-backend) pack)
  (with-backend-lock (backend)
    (dolist (question (competency-pack-questions pack))
      (setf (gethash (competency-question-cq-code question) (backend-questions backend))
            (copy-record question))))
  pack)

(defun list-competency-questions (backend &key pack)
  "Global competency questions, sorted by code; optionally only those of domain PACK."
  (with-backend-lock (backend)
    (sort-by-key
     (loop for question being the hash-values of (backend-questions backend)
           when (or (null pack) (equal pack (competency-question-domain-pack question)))
             collect (copy-record question)))))

;;; Events

(defmethod list-events ((backend memory-backend) &key since cluster-id limit)
  (when limit
    (unless (and (integerp limit) (>= limit 0))
      (invalid "limit" "~S is not a non-negative integer." limit)))
  (with-backend-lock (backend)
    (let ((events (loop for event being the hash-values of (backend-events backend)
                        when (and (or (null since) (string> (or (event-created-at event) "") since))
                                  (or (null cluster-id) (string= cluster-id (event-cluster-id event))))
                          collect event)))
      (setf events (sort events (lambda (a b)
                                  (let ((ta (or (event-created-at a) "")) (tb (or (event-created-at b) "")))
                                    (or (string< ta tb)
                                        (and (string= ta tb) (string< (event-id a) (event-id b))))))))
      (mapcar #'copy-record (if limit (subseq events 0 (min limit (length events))) events)))))

;;; Entity vectors

(defun vector-table (backend cluster-id model)
  (let ((key (list cluster-id model)))
    (or (gethash key (backend-vectors backend))
        (setf (gethash key (backend-vectors backend)) (make-hash-table :test 'equal)))))

(defmethod store-entity-vectors ((backend memory-backend) cluster-id model rows)
  (check-cluster-id cluster-id)
  (let ((checked (loop for (qid text-hash vector) in rows
                       do (check-qid qid)
                          (unless (typep vector `(simple-array single-float (,+embedding-dimension+)))
                            (invalid "embedding" "Vector for ~A is not a (simple-array single-float (~D))."
                                     qid +embedding-dimension+))
                       collect (list qid text-hash (copy-seq vector)))))
    (with-backend-lock (backend)
      (let ((table (vector-table backend cluster-id model)))
        (loop for (qid text-hash vector) in checked
              do (setf (gethash qid table) (list text-hash vector))))))
  (length rows))

(defmethod load-entity-vectors ((backend memory-backend) cluster-id model)
  (with-backend-lock (backend)
    (let* ((table (gethash (list cluster-id model) (backend-vectors backend)))
           (rows (when table
                   (sort (loop for qid being the hash-keys of table using (hash-value entry)
                               collect (list qid (second entry) (copy-seq (first entry))))
                         #'string< :key #'first))))
      (values (mapcar #'first rows) (pack-vector-rows rows) (map 'simple-vector #'third rows)))))

(defun entity-vector-text-hashes (backend cluster-id model)
  "Alist (qid . text-hash) of the stored vectors, sorted by QID."
  (with-backend-lock (backend)
    (let ((table (gethash (list cluster-id model) (backend-vectors backend))))
      (when table
        (sort (loop for qid being the hash-keys of table using (hash-value entry)
                    collect (cons qid (first entry)))
              #'string< :key #'car)))))
