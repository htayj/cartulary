(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(cluster-state state-snapshot state-cluster state-cluster-id state-version state-wm state-jtms
            state-term-index state-findings exact-matches cluster-gate-premises
            with-cluster-transaction commit-to-state check-revision-mutable cluster-superseded-by
            object-ref-key)))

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

(defun object-ref-key (object)
  "Equality key of an object ref, matching FACT-OBJECT-KEY."
  (if (entity-object-p object)
      (object-qid object)
      (json-string (encode-field-value :object-ref object))))

(defun build-term-index (snapshot)
  "normalize-term → sorted QIDs whose slug, canonical name or an alias normalizes to it."
  (let ((index (make-hash-table :test 'equal)))
    (dolist (entity (snapshot-entities snapshot))
      (dolist (text (list* (entity-slug entity) (entity-canonical-name entity) (entity-aliases entity)))
        (when text
          (let ((term (normalize-term text)))
            (when (plusp (length term))
              (pushnew (entity-qid entity) (gethash term index) :test #'string=))))))
    (maphash (lambda (term qids) (setf (gethash term index) (sort qids #'string<))) index)
    index))

(defun exact-matches (state names)
  "QIDs whose normalized slug, canonical name or alias equals a normalized NAME, sorted."
  (let ((index (state-term-index state)))
    (sort (remove-duplicates
           (loop for name in names
                 when (stringp name)
                   append (copy-list (gethash (normalize-term name) index)))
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
         (state (make-instance 'cluster-state
                               :snapshot snapshot
                               :wm (build-wm-index snapshot :imports imports)
                               :jtms (cartulary.jtms:jtms-from-snapshot
                                      snapshot :gate-premises (cluster-gate-premises kb cluster imports))
                               :term-index (build-term-index snapshot))))
    (setf (state-findings state) (derive-cluster-findings kb cluster state))
    state))

;;; Commit and retry

(defun note-retry (kb)
  (bt:with-lock-held ((kb-lock kb))
    (incf (kb-retry-count kb))))

(defun call-with-cluster-retries (kb cluster-id function)
  "Run FUNCTION under CLUSTER-ID's lock. A lost compare-and-swap reloads the cluster and
reruns FUNCTION, at most KB-MAX-RETRIES times; any other non-local exit drops the cached
state so a half-applied JTMS is never reused."
  (with-cluster-lock (kb cluster-id)
    (loop for attempt from 0
          do (let ((done nil))
               (unwind-protect
                    (handler-case (return (multiple-value-prog1 (funcall function) (setf done t)))
                      (stale-cluster-version (condition)
                        (when (>= attempt (kb-max-retries kb))
                          (error condition))
                        (note-retry kb)
                        (setf done t)
                        (refresh-cluster-state kb cluster-id)))
                 (unless done (drop-cluster-state kb cluster-id)))))))

(defun commit-to-state (kb state changeset)
  "Commit CHANGESET against STATE's version and install the rebuilt state. → the new state."
  (let ((cluster-id (state-cluster-id state)))
    (unless (= (changeset-expected-version changeset) (state-version state))
      (invalid "expected_version" "Changeset expects ~D but the state is at ~D."
               (changeset-expected-version changeset) (state-version state)))
    (commit-changeset (kb-backend kb) changeset)
    (install-state kb (build-cluster-state kb (load-cluster-snapshot (kb-backend kb) cluster-id)))))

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
