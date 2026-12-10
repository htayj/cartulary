(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cluster-state state-snapshot state-cluster state-cluster-id state-version state-wm state-jtms
            state-term-index state-findings exact-matches cluster-gate-premises
            with-cluster-transaction commit-to-state check-revision-mutable check-expected-version
            cluster-superseded-by object-ref-key *forward-rule-materializer*)))

(defvar *forward-rule-materializer* nil
  "Hook bound by rules-declarative.lisp: (fn wm jtms) -> count of materialized forward facts.")

;;; Cluster state: everything derived from one snapshot. Rebuilt on load and after
;;; every commit; never persisted.

(defclass cluster-state ()
  ((snapshot :initarg :snapshot :reader state-snapshot)
   (wm :initarg :wm :reader state-wm)
   (jtms :initarg :jtms :reader state-jtms)
   (term-index :initarg :term-index :reader state-term-index)
   (findings :initform '() :accessor state-findings)))

(defun state-cluster (state) (snapshot-cluster (state-snapshot state)))
(defun state-cluster-id (state) (cluster-id (state-cluster state)))
(defun state-version (state) (cluster-version (state-cluster state)))

(defmethod wm-of ((state cluster-state)) (state-wm state))

(defun build-term-index (snapshot)
  "normalize-term → sorted QIDs whose slug, canonical name or an alias normalizes to it."
  (let ((index (make-hash-table :test 'equal)))
    (dolist (entity (snapshot-entities snapshot))
      (dolist (text (list* (entity-slug entity) (entity-canonical-name entity) (entity-aliases entity)))
        (when text
          (let ((term (if (typep text 'simple-base-string)
                          ;; On SBCL base strings contain ASCII only; NFKC is identity.
                          (remove-if-not #'alphanumericp (string-downcase text))
                          (normalize-term text))))
            (when (plusp (length term))
              (pushnew (entity-qid entity) (gethash term index) :test #'string=))))))
    (maphash (lambda (term qids) (setf (gethash term index) (sort qids #'string<))) index)
    index))

(defun exact-matches (state names &key include-tombstoned)
  "QIDs whose normalized slug, canonical name or alias equals a normalized NAME, sorted.
Excludes tombstoned entities unless INCLUDE-TOMBSTONED is true."
  (let ((index (state-term-index state))
        (wm (state-wm state)))
    (sort (remove-duplicates
           (loop for name in names
                 when (stringp name)
                   append (loop for qid in (gethash (normalize-term name) index)
                                for ent = (gethash qid (wm-entities wm))
                                when (or include-tombstoned (null ent) (not (entity-tombstoned-p ent)))
                                  collect qid))
           :test #'string=)
          #'string<)))

(defgeneric cluster-gate-premises (kb cluster import-snapshots)
  (:documentation "Alist (premise-id . in-p) of synthetic JTMS premises for CLUSTER.")
  (:method (kb cluster import-snapshots)
    (declare (ignore kb cluster import-snapshots))
    '()))

(defmethod cluster-gate-premises (kb (cluster app-design-cluster) import-snapshots)
  (declare (ignore kb))
  (loop for snapshot in import-snapshots
        for imported = (snapshot-cluster snapshot)
        when (typep imported 'synthesis-cluster)
          collect (cons (cartulary.jtms:gate-premise-id (cluster-id imported))
                        (eq (cluster-gate-status imported) :ready))))

(defun build-cluster-state (kb snapshot)
  (let* ((cluster (snapshot-cluster snapshot))
         (imports (import-snapshots kb cluster))
         (wm (build-wm-index snapshot :imports imports))
         (jtms (cartulary.jtms:jtms-from-snapshot
                snapshot :gate-premises (cluster-gate-premises kb cluster imports)))
         (state (make-instance 'cluster-state
                               :snapshot snapshot
                               :wm wm
                               :jtms jtms
                               :term-index (build-term-index snapshot))))
    (when (and (wm-forward-rules wm) *forward-rule-materializer*)
      (funcall *forward-rule-materializer* wm jtms))
    (setf (state-findings state) (derive-cluster-findings kb cluster state))
    state))

;;; Commit and retry

(defun note-retry (kb)
  (bt:with-lock-held ((kb-lock kb))
    (incf (kb-retry-count kb))))

(defun retry-backoff ()
  "Pause 1-5 ms, uniformly jittered, so replicas that lost a compare-and-swap do not retry in lockstep."
  (sleep (+ 0.001 (random 0.004))))

(defun check-expected-version (state expected-version)
  "When EXPECTED-VERSION is non-nil, validate it and signal STALE-CLUSTER-VERSION on mismatch."
  (when expected-version
    (unless (and (integerp expected-version) (>= expected-version 0))
      (invalid "expected_version" "~S is not a non-negative integer." expected-version))
    (let ((actual (state-version state)))
      (unless (= expected-version actual)
        (error 'stale-cluster-version
               :expected expected-version :actual actual
               :message (format nil "~A is at version ~D, not ~D."
                                (state-cluster-id state) actual expected-version))))))

(defun call-with-cluster-retries (kb cluster-id function &key (retry-on-stale t))
  "Run FUNCTION under CLUSTER-ID's lock. A lost compare-and-swap (another replica committed
first) pauses for a short jittered interval, reloads the cluster and reruns FUNCTION, at most
KB-MAX-RETRIES times (unless RETRY-ON-STALE is NIL, e.g. when caller passed expected_version);
any other non-local exit drops the cached state so a half-applied JTMS is never reused."
  (with-cluster-lock (kb cluster-id)
    (loop for attempt from 0
          do (let ((done nil))
               (unwind-protect
                    (handler-case (return (multiple-value-prog1 (funcall function) (setf done t)))
                      (stale-cluster-version (condition)
                        (when (or (not retry-on-stale) (>= attempt (kb-max-retries kb)))
                          (error condition))
                        (note-retry kb)
                        (setf done t)
                        (retry-backoff)
                        (refresh-cluster-state kb cluster-id)))
                 (unless done (drop-cluster-state kb cluster-id)))))))

(defun copy-field-tree (value)
  (typecase value
    (string (copy-seq value))
    (cons (cons (copy-field-tree (car value)) (copy-field-tree (cdr value))))
    (vector (map 'vector #'copy-field-tree value))
    (hash-table (alexandria:copy-hash-table value :key #'copy-field-tree))
    (t value)))

(defun copy-state-record (record)
  (let ((copy (allocate-instance (class-of record))))
    (dolist (field (record-spec-fields (record-spec-for record)) copy)
      (let ((slot (field-slot field)))
        (setf (slot-value copy slot) (copy-field-tree (slot-value record slot)))))))

(defun committed-snapshot (old changeset version)
  ;; Readers of OLD (including concurrent importing clusters) retain their
  ;; version. Share untouched records and list tails; copy before modifying.
  (let* ((cluster (copy-state-record (or (changeset-cluster-record changeset) (snapshot-cluster old))))
         (snapshot (make-cluster-snapshot :cluster cluster))
         (indexes (make-hash-table)))
    (dolist (entry +snapshot-record-slots+)
      (setf (slot-value snapshot (cdr entry)) (slot-value old (cdr entry))))
    (setf (cluster-version cluster) version
          (cluster-created-at cluster) (cluster-created-at (snapshot-cluster old))
          (cluster-last-commit cluster) (changeset-commit-id changeset))
    (labels ((record-slot (record)
               (cdr (assoc (record-spec-name (record-spec-for record)) +snapshot-record-slots+)))
             (cells (slot key)
               ;; Index the writable list cells once, even for a cascading retraction.
               (or (gethash slot indexes)
                   (let ((index (make-hash-table :test 'equal)))
                     (loop for cell on (setf (slot-value snapshot slot) (copy-list (slot-value snapshot slot)))
                           do (setf (gethash (funcall key (car cell)) index) cell))
                     (setf (gethash slot indexes) index))))
             (editable (slot key id)
               (let ((cell (gethash id (cells slot key))))
                 (setf (car cell) (copy-state-record (car cell))))))
      (dolist (record (changeset-inserts changeset))
        (unless (typep record 'event)
          (push (copy-state-record record) (slot-value snapshot (record-slot record)))))
      (dolist (record (changeset-upserts changeset))
        (let* ((slot (record-slot record)) (index (cells slot #'record-sort-key))
               (key (record-sort-key record)) (cell (gethash key index))
               (copy (copy-state-record record)))
          (if cell
              (setf (car cell) copy)
              (setf (gethash key index) (push copy (slot-value snapshot slot))))))
      (loop for (op . args) in (changeset-updates changeset)
            do (flet ((arg (key) (getf args key)))
                 (ecase op
                   (:fact-status
                    (let ((f (editable 'cartulary.core::facts #'fact-id (arg :fact-id))))
                      (setf (fact-status f) (arg :status)
                            (fact-retracted-at f) (copy-seq (arg :retracted-at))
                            (fact-retraction-cause f) (copy-seq (arg :cause)))))
                   (:justification-detail
                    (setf (justification-detail
                           (editable 'cartulary.core::justifications #'justification-id (arg :justification-id)))
                          (copy-field-tree (arg :detail))))
                   (:entity-define
                    (let ((cell (gethash (arg :qid) (cells 'cartulary.core::entities #'entity-qid))))
                      (setf (car cell) (copy-state-record (arg :entity)))))
                   (:entity-aliases
                    (setf (entity-aliases (editable 'cartulary.core::entities #'entity-qid (arg :qid)))
                          (copy-field-tree (arg :aliases))))
                   (:entity-tombstone
                    (setf (entity-tombstoned-p (editable 'cartulary.core::entities #'entity-qid (arg :qid)))
                          (and (arg :tombstoned) t)))
                   (:entity-rename
                    (let* ((old-qid (arg :old-qid))
                           (new-qid (arg :new-qid))
                           (new-slug (arg :new-slug))
                           (aliases (copy-field-tree (arg :aliases)))
                           (cell (gethash old-qid (cells 'cartulary.core::entities #'entity-qid)))
                           (old-ent (car cell)))
                      (setf (car cell)
                            (make-entity :cluster-id (entity-cluster-id old-ent) :slug new-slug
                                         :canonical-name (copy-field-tree (entity-canonical-name old-ent))
                                         :aliases aliases
                                         :summary (copy-field-tree (entity-summary old-ent))
                                         :type-slug (copy-field-tree (entity-type-slug old-ent))
                                         :meta-kind (entity-meta-kind old-ent)
                                         :stub-p (entity-stub-p old-ent)
                                         :tombstoned-p (entity-tombstoned-p old-ent)
                                         :created-by (copy-field-tree (entity-created-by old-ent))
                                         :created-at (copy-field-tree (entity-created-at old-ent))))
                      (setf (slot-value snapshot 'cartulary.core::facts)
                            (mapcar (lambda (f)
                                      (let ((s-hit (string= (fact-subject f) old-qid))
                                            (o-hit (and (entity-object-p (fact-object f))
                                                        (string= (object-qid (fact-object f)) old-qid))))
                                        (if (or s-hit o-hit)
                                            (let ((copy (copy-state-record f)))
                                              (when s-hit (setf (fact-subject copy) (copy-seq new-qid)))
                                              (when o-hit (setf (fact-object copy) (make-entity-object (copy-seq new-qid))))
                                              copy)
                                            f)))
                                    (slot-value snapshot 'cartulary.core::facts)))
                      (setf (slot-value snapshot 'cartulary.core::alignments)
                            (mapcar (lambda (al)
                                      (let ((l-hit (string= (alignment-left-qid al) old-qid))
                                            (r-hit (string= (alignment-right-qid al) old-qid))
                                            (d-hit (member old-qid (alignment-distinguishing-invariant-qids al)
                                                           :test #'string=)))
                                        (if (or l-hit r-hit d-hit)
                                            (let ((copy (copy-state-record al)))
                                              (when l-hit (setf (alignment-left-qid copy) (copy-seq new-qid)))
                                              (when r-hit (setf (alignment-right-qid copy) (copy-seq new-qid)))
                                              (when d-hit
                                                (setf (alignment-distinguishing-invariant-qids copy)
                                                      (mapcar (lambda (q) (if (string= q old-qid) (copy-seq new-qid) q))
                                                              (alignment-distinguishing-invariant-qids copy))))
                                              copy)
                                            al)))
                                    (slot-value snapshot 'cartulary.core::alignments)))
                      (clrhash indexes)))
                   (:anchor-coverage
                    (let ((r (editable 'cartulary.core::anchors #'source-anchor-id (arg :anchor-id))))
                      (setf (source-anchor-coverage-status r) (arg :status))
                      (when (arg :rationale) (setf (source-anchor-scope-rationale r) (copy-seq (arg :rationale))))))
                   (:derivation-status
                    (setf (derivation-status (editable 'cartulary.core::derivations #'derivation-id (arg :derivation-id)))
                          (arg :status)))
                   (:profile-active
                    (setf (synthesis-profile-active-p
                           (editable 'cartulary.core::profiles #'synthesis-profile-id (arg :profile-id)))
                          (and (arg :active) t)))
                   (:cluster-gate (setf (cluster-gate-status cluster) (arg :gate-status)))
                   (:rule-delete
                    (setf (slot-value snapshot 'cartulary.core::rules)
                          (remove (arg :name) (slot-value snapshot 'cartulary.core::rules)
                                  :key #'rule-name :test #'string=)))))))
    snapshot))

(defun commit-to-state (kb state changeset)
  "Commit against STATE, then publish a rebuilt state at the version returned by CAS."
  (unless (and (equal (state-cluster-id state) (changeset-cluster-id changeset))
               (= (changeset-expected-version changeset) (state-version state)))
    (invalid "expected_version" "Changeset must target the cached cluster and version."))
  (let* ((version (commit-changeset (kb-backend kb) changeset))
         (snapshot (committed-snapshot (state-snapshot state) changeset version)))
    (install-state kb (build-cluster-state kb snapshot))))

;;; Superseded revisions

(defun cluster-superseded-by (kb cluster)
  "The id of the next revision of CLUSTER when one exists, else NIL."
  (let ((revision (cluster-id-revision (cluster-id cluster))))
    (when revision
      (let ((next (cluster-id-at-revision (cluster-id cluster) (1+ revision))))
        (when (find next (list-cluster-records (kb-backend kb) :layer (cluster-layer-kind cluster))
                    :key #'cluster-id :test #'string=)
          next)))))

(defun check-revision-mutable (kb cluster)
  (alexandria:when-let ((next (cluster-superseded-by kb cluster)))
    (error 'revision-immutable :cluster-id (cluster-id cluster) :superseded-by next
                               :message (format nil "~A was superseded by ~A." (cluster-id cluster) next))))
