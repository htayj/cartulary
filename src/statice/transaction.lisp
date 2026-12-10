(in-package #:cartulary.statice)

;;; Explicit lexical transactions with nested savepoints, RYOW overlay, CAS retry,
;;; and *RESTART-TESTING* fault injection.

(defvar *current-tx* nil
  "Dynamically bound active STATICE-TX, or NIL outside a transaction.")

(defvar *restart-testing* nil
  "Fault-injection control for testing transaction retries.
When a positive integer N, decrements N and signals RESTARTABLE-TRANSACTION-ABORT on commit.
When T or :ALWAYS, signals RESTARTABLE-TRANSACTION-ABORT on every attempt.")

(defvar *tx-id-counter* 0)

(defstruct (tx-frame (:copier nil))
  (created-entities (make-hash-table :test 'equal)) ; qid -> plist (:slug :type :type-name :canonical-name :handle)
  (deleted-entities (make-hash-table :test 'equal)) ; qid -> on-references-policy (:reject | :retract)
  (scalar-writes (make-hash-table :test 'equal))    ; (qid . pred-slug) -> (:value obj-ref) | (:null)
  (set-replaces (make-hash-table :test 'equal))     ; (qid . pred-slug) -> hash-table(obj-key -> obj-ref)
  (set-adds (make-hash-table :test 'equal))         ; (qid . pred-slug) -> hash-table(obj-key -> obj-ref)
  (set-removes (make-hash-table :test 'equal)))     ; (qid . pred-slug) -> hash-table(obj-key -> t)

(defstruct (statice-tx (:conc-name tx-) (:copier nil))
  (id 0 :type integer)
  (database nil)
  (base-version 0 :type integer)
  (read-only-p nil :type boolean)
  (frames '() :type list))

(defun tx-active-for-p (db)
  (and *current-tx* (eq (tx-database *current-tx*) db)))

(defun tx-top-frame (&optional (tx *current-tx*))
  (first (tx-frames tx)))

(defun tx-frame-dirty-p (frame)
  (or (plusp (hash-table-count (tx-frame-created-entities frame)))
      (plusp (hash-table-count (tx-frame-deleted-entities frame)))
      (plusp (hash-table-count (tx-frame-scalar-writes frame)))
      (plusp (hash-table-count (tx-frame-set-replaces frame)))
      (plusp (hash-table-count (tx-frame-set-adds frame)))
      (plusp (hash-table-count (tx-frame-set-removes frame)))))

(defun tx-dirty-p (&optional (tx *current-tx*))
  (and tx (some #'tx-frame-dirty-p (tx-frames tx))))

(defun tx-require-writable (&optional (tx *current-tx*))
  (when (and tx (tx-read-only-p tx))
    (error 'read-only-transaction-error)))

;;; Savepoint merging (inner normal exit -> parent frame)

(defun ensure-subtable (table key)
  (or (gethash key table)
      (setf (gethash key table) (make-hash-table :test 'equal))))

(defun merge-tx-frame (inner parent)
  "Merge INNER savepoint delta into PARENT frame."
  (maphash (lambda (qid info)
             (remhash qid (tx-frame-deleted-entities parent))
             (setf (gethash qid (tx-frame-created-entities parent)) info))
           (tx-frame-created-entities inner))
  (maphash (lambda (qid policy)
             (setf (gethash qid (tx-frame-deleted-entities parent)) policy))
           (tx-frame-deleted-entities inner))
  (maphash (lambda (key write)
             (setf (gethash key (tx-frame-scalar-writes parent)) write))
           (tx-frame-scalar-writes inner))
  (maphash (lambda (key map)
             (setf (gethash key (tx-frame-set-replaces parent))
                   (alexandria:copy-hash-table map))
             (remhash key (tx-frame-set-adds parent))
             (remhash key (tx-frame-set-removes parent)))
           (tx-frame-set-replaces inner))
  (maphash (lambda (key rem-map)
             (let ((rep (gethash key (tx-frame-set-replaces parent)))
                   (adds (gethash key (tx-frame-set-adds parent))))
               (maphash (lambda (okey v)
                          (declare (ignore v))
                          (when adds (remhash okey adds))
                          (if rep
                              (remhash okey rep)
                              (setf (gethash okey (ensure-subtable (tx-frame-set-removes parent) key)) t)))
                        rem-map)))
           (tx-frame-set-removes inner))
  (maphash (lambda (key add-map)
             (let ((rep (gethash key (tx-frame-set-replaces parent)))
                   (rems (gethash key (tx-frame-set-removes parent))))
               (maphash (lambda (okey oref)
                          (when rems (remhash okey rems))
                          (if rep
                              (setf (gethash okey rep) oref)
                              (setf (gethash okey (ensure-subtable (tx-frame-set-adds parent) key)) oref)))
                        add-map)))
           (tx-frame-set-adds inner)))

;;; Overlay read helpers (RYOW across frames from outermost to innermost)

(defun tx-entity-deleted-p (tx qid)
  (when tx
    (loop for frame in (tx-frames tx)
          do (when (nth-value 1 (gethash qid (tx-frame-deleted-entities frame)))
               (return t))
             (when (nth-value 1 (gethash qid (tx-frame-created-entities frame)))
               (return nil)))))

(defun tx-created-entity-info (tx qid)
  (when tx
    (loop for frame in (tx-frames tx)
          for info = (gethash qid (tx-frame-created-entities frame))
          when info return info)))

(defun tx-effective-scalar (tx wm qid pred-slug)
  "Return (values obj-ref present-p) reading through TX frames then committed WM."
  (when tx
    (let ((key (cons qid pred-slug)))
      (dolist (frame (tx-frames tx))
        (multiple-value-bind (write found) (gethash key (tx-frame-scalar-writes frame))
          (when found
            (if (eq (first write) :null)
                (return-from tx-effective-scalar (values nil nil))
                (return-from tx-effective-scalar (values (second write) t))))))))
  ;; Fall through to committed WM
  (let* ((facts (engine::wm-facts-about wm qid pred-slug))
         (fact (find-if-not (lambda (f) (core:absent-object-p (core:fact-object f))) facts)))
    (if fact
        (values (core:fact-object fact) t)
        (values nil nil))))

(defun tx-effective-set-map (tx wm qid pred-slug)
  "Return hash-table(obj-key -> obj-ref) for set-valued (QID, PRED-SLUG) reading through TX frames + WM."
  (let ((acc (make-hash-table :test 'equal)))
    ;; Seed from committed WM (unless entity was created in this tx)
    (unless (and tx (tx-created-entity-info tx qid))
      (dolist (f (engine::wm-facts-about wm qid pred-slug))
        (let ((obj (core:fact-object f)))
          (unless (core:absent-object-p obj)
            (setf (gethash (engine:object-ref-key obj) acc) obj)))))
    ;; Apply frames outermost -> innermost
    (when tx
      (let ((key (cons qid pred-slug)))
        (dolist (frame (reverse (tx-frames tx)))
          (alexandria:when-let ((rep (gethash key (tx-frame-set-replaces frame))))
            (clrhash acc)
            (maphash (lambda (k v) (setf (gethash k acc) v)) rep))
          (alexandria:when-let ((rems (gethash key (tx-frame-set-removes frame))))
            (maphash (lambda (k v) (declare (ignore v)) (remhash k acc)) rems))
          (alexandria:when-let ((adds (gethash key (tx-frame-set-adds frame))))
            (maphash (lambda (k v) (setf (gethash k acc) v)) adds)))))
    acc))

;;; Outermost atomic commit to Cartulary

(defun maybe-inject-restart-abort ()
  (cond ((and (integerp *restart-testing*) (plusp *restart-testing*))
         (decf *restart-testing*)
         (error 'restartable-transaction-abort
                :reason "Injected abort via *RESTART-TESTING* counter."))
        ((or (eq *restart-testing* t) (eq *restart-testing* :always))
         (error 'restartable-transaction-abort
                :reason "Injected abort via *RESTART-TESTING*."))
        (t nil)))

(defun commit-tx (tx)
  "Commit outermost TX atomically into Cartulary via MUTATE with EXPECTED-VERSION CAS."
  (maybe-inject-restart-abort)
  (let* ((frame (tx-top-frame tx))
         (db (tx-database tx))
         (kb (database-kb db))
         (cid (database-cluster-id db))
         (base-version (tx-base-version tx)))
    (unless (tx-frame-dirty-p frame)
      (return-from commit-tx nil))
    (let* ((state (engine:ensure-cluster-state kb cid))
           (wm (engine:state-wm state))
           (entity-specs '())
           (untells '())
           (facts '())
           (touched-sets (make-hash-table :test 'equal))
           (deletes '())
           (installed-handles '()))
      ;; 1. Collect newly created entities (excluding any also deleted in the same tx)
      (maphash (lambda (qid info)
                 (unless (nth-value 1 (gethash qid (tx-frame-deleted-entities frame)))
                   (push (list :slug (getf info :slug)
                               :type (getf info :type)
                               :canonical-name (getf info :canonical-name)
                               :force-new t)
                         entity-specs)
                   (push (cons qid (getf info :handle)) installed-handles)))
               (tx-frame-created-entities frame))
      ;; 2. Collect scalar writes
      (maphash (lambda (key write)
                 (destructuring-bind (qid . pred-slug) key
                   (unless (nth-value 1 (gethash qid (tx-frame-deleted-entities frame)))
                     (let ((existing (engine::wm-facts-about wm qid pred-slug)))
                       (if (eq (first write) :null)
                           (dolist (f existing)
                             (push (list :fact-id (core:fact-id f)
                                         :reason "statice set-attribute-value-to-null")
                                   untells))
                           (let* ((obj-ref (second write))
                                  (okey (engine:object-ref-key obj-ref))
                                  (already nil))
                             (dolist (f existing)
                               (if (string= (engine:object-ref-key (core:fact-object f)) okey)
                                   (setf already t)
                                   (push (list :fact-id (core:fact-id f)
                                               :reason "statice scalar attribute update")
                                         untells)))
                             (unless already
                               (push (list :subject qid :predicate pred-slug :object obj-ref)
                                     facts))))))))
               (tx-frame-scalar-writes frame))
      ;; 3. Collect set-valued mutations
      (dolist (tbl (list (tx-frame-set-replaces frame)
                         (tx-frame-set-adds frame)
                         (tx-frame-set-removes frame)))
        (maphash (lambda (key v)
                   (declare (ignore v))
                   (setf (gethash key touched-sets) t))
                 tbl))
      (maphash (lambda (key v)
                 (declare (ignore v))
                 (destructuring-bind (qid . pred-slug) key
                   (unless (nth-value 1 (gethash qid (tx-frame-deleted-entities frame)))
                     (let ((desired (tx-effective-set-map tx wm qid pred-slug))
                           (existing (engine::wm-facts-about wm qid pred-slug))
                           (existing-keys (make-hash-table :test 'equal)))
                       (dolist (f existing)
                         (let ((k (engine:object-ref-key (core:fact-object f))))
                           (setf (gethash k existing-keys) t)
                           (unless (nth-value 1 (gethash k desired))
                             (push (list :fact-id (core:fact-id f)
                                         :reason "statice set member removed")
                                   untells))))
                       (maphash (lambda (k obj-ref)
                                  (unless (gethash k existing-keys)
                                    (push (list :subject qid :predicate pred-slug :object obj-ref)
                                          facts)))
                                desired)))))
               touched-sets)
      ;; 4. Collect entity deletes (for entities that actually existed in committed WM)
      (maphash (lambda (qid policy)
                 (when (engine::wm-entity wm qid)
                   (push (cons qid policy) deletes)))
               (tx-frame-deleted-entities frame))
      ;; 5. Execute atomic Cartulary mutate with CAS expected-version
      (let ((cur-ver base-version))
        (when (or entity-specs untells facts)
          (handler-case
              (let ((res (core:mutate kb cid
                                      :expected-version cur-ver
                                      :agent-id "statice"
                                      :source-ref "statice:transaction"
                                      :untells (nreverse untells)
                                      :entities (nreverse entity-specs)
                                      :facts (nreverse facts)
                                      :on-conflict :reject)))
                (setf cur-ver (getf res :cluster-version)))
            (core:stale-cluster-version (c)
              (error 'restartable-transaction-abort
                     :cause c
                     :reason (format nil "CAS version conflict: ~A" c)))
            (core:uniqueness-violation (c)
              (error 'unique-violation
                     :attribute (core:uniqueness-violation-predicate c)
                     :existing-entity (core:uniqueness-violation-existing-subject c)
                     :cause c
                     :message (format nil "Unique key violation: ~A" c)))))
        ;; 6. Execute entity deletions
        (dolist (del (nreverse deletes))
          (destructuring-bind (qid . policy) del
            (handler-case
                (let ((res (core:delete-entity kb cid qid
                                               :expected-version cur-ver
                                               :on-references policy
                                               :agent-id "statice"
                                               :reason "statice delete-entity")))
                  (setf cur-ver (getf res :cluster-version)))
              (core:stale-cluster-version (c)
                (error 'restartable-transaction-abort
                       :cause c
                       :reason (format nil "CAS version conflict on delete: ~A" c)))
              (core:entity-referenced (c)
                (error 'entity-referenced-error
                       :entity qid
                       :cause c
                       :message (format nil "Cannot delete ~A: referenced by :NO-NULLS attribute (~A)." qid c)))))))
      ;; 7. Finish routine: invalidate deleted handles BEFORE installing new handles (S466 order)
      (bt:with-lock-held ((database-lock db))
        (maphash (lambda (qid policy)
                   (declare (ignore policy))
                   (alexandria:when-let ((h (gethash qid (database-handles db))))
                     (setf (handle-deleted-p h) t)
                     (remhash qid (database-handles db))))
                 (tx-frame-deleted-entities frame))
        (dolist (pair installed-handles)
          (setf (gethash (car pair) (database-handles db)) (cdr pair)))))))

(defun call-with-transaction (thunk &key (automatic-retry t) (max-retries 100) (read-only nil))
  (let ((db (require-database)))
    (cond
      ;; Nested transaction -> push savepoint frame onto active transaction!
      ((tx-active-for-p db)
       (let ((frame (make-tx-frame))
             (succeeded nil)
             (results nil))
         (push frame (tx-frames *current-tx*))
         (unwind-protect
              (progn
                (setf results (multiple-value-list (funcall thunk))
                      succeeded t))
           (let ((popped (pop (tx-frames *current-tx*))))
             (when succeeded
               (merge-tx-frame popped (tx-top-frame *current-tx*)))))
         (values-list results)))
      ;; Outermost transaction -> CAS retry loop!
      (t
       (let ((kb (database-kb db))
             (cid (database-cluster-id db))
             (limit (max 1 (or max-retries 100))))
         (loop for attempt from 1
               do (let* ((state (engine:ensure-cluster-state kb cid))
                         (tx (make-statice-tx :id (incf *tx-id-counter*)
                                              :database db
                                              :base-version (engine:state-version state)
                                              :read-only-p (and read-only t)
                                              :frames (list (make-tx-frame))))
                         (*current-tx* tx))
                    (block attempt-block
                      (handler-bind
                          ((restartable-transaction-abort
                             (lambda (c)
                               (let ((should-retry
                                       (cond ((null automatic-retry) nil)
                                             ((eq automatic-retry t) t)
                                             ((symbolp automatic-retry) (typep c automatic-retry))
                                             (t nil))))
                                 (when should-retry
                                   (engine:refresh-cluster-state kb cid)
                                   (when (>= attempt limit)
                                     (error 'transaction-retry-limit-exceeded
                                            :attempts attempt
                                            :max-retries limit
                                            :last-condition c
                                            :message (format nil "Transaction retry limit (~D) exceeded: ~A"
                                                             limit c)))
                                   (return-from attempt-block nil))))))
                        (let ((results (multiple-value-list (funcall thunk))))
                          (commit-tx tx)
                          (return (values-list results))))))))))))

(defmacro with-transaction ((&key (automatic-retry t) (max-retries 100) (read-only nil)) &body body)
  "Execute BODY in a Statice transaction with nested savepoint rollback and automatic CAS retry."
  `(call-with-transaction (lambda () ,@body)
                          :automatic-retry ,automatic-retry
                          :max-retries ,max-retries
                          :read-only ,read-only))
