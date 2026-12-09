(defpackage #:cartulary.ltms
  (:use #:cl #:cartulary.core)
  (:export
   #:ltms #:make-ltms
   #:ltms-node #:ltms-node-id #:ltms-node-truth #:ltms-node-premise-p #:ltms-node-assumption-p
   #:ltms-clause #:ltms-clause-id #:ltms-clause-literals #:ltms-clause-mnemonic
   #:ltms-clause-rule-name #:ltms-clause-nogood-p #:ltms-clause-enabled-p
   #:ltms-contradiction #:contradiction-clause #:contradiction-culprits
   #:contradiction-nogood #:contradiction-summary
   #:ensure-ltms-node #:find-ltms-node #:node-truth
   #:add-clause #:assert-true #:assert-false
   #:add-implication #:add-at-most-one #:add-one-of
   #:propagate #:ltms-contradictions #:ltms-nogoods #:culprit-premises
   #:explain-ltms-node))

(in-package #:cartulary.ltms)

;;; Lightweight McAllester-style propositional clausal LTMS (Wave B3).
;;; 4-valued truth lattice: :unknown, :true, :false, :contradictory.
;;; Clauses are disjunctions of signed literals ((:pos . node) | (:neg . node)).
;;; Supports unit propagation (BCP), one-of / at-most-one choice constraints,
;;; nogood derivation, and culprit premise/assumption extraction.

(defstruct (ltms-node (:constructor make-ltms-node (id)) (:copier nil))
  (id "" :type string)
  (truth :unknown :type keyword)
  (premise-p nil :type boolean)
  (assumption-p nil :type boolean)
  (support-clause nil)
  (pos-clauses '() :type list)
  (neg-clauses '() :type list))

(defstruct (ltms-clause (:constructor %make-ltms-clause) (:copier nil))
  (id nil)
  (literals '() :type list)
  (mnemonic nil)
  (rule-name nil)
  (enabled-p t :type boolean)
  (nogood-p nil :type boolean))

(defstruct (ltms-contradiction (:conc-name contradiction-) (:copier nil))
  (clause nil)
  (culprits '() :type list)
  (nogood nil)
  (summary "" :type string))

(defclass ltms ()
  ((nodes :initform (make-hash-table :test 'equal) :reader ltms-nodes)
   (node-vector :initform (make-array 32 :adjustable t :fill-pointer 0) :reader ltms-node-vector)
   (clauses :initform (make-array 32 :adjustable t :fill-pointer 0) :reader ltms-clauses)
   (contradictions :initform '() :accessor ltms-contradictions-list)
   (nogoods :initform '() :accessor ltms-nogoods-list)
   (nogood-keys :initform (make-hash-table :test 'equal) :reader ltms-nogood-keys)))

(defun make-ltms ()
  (make-instance 'ltms))

(defun find-ltms-node (ltms id)
  (gethash id (ltms-nodes ltms)))

(defun ensure-ltms-node (ltms id &key premise assumption)
  (let ((node (or (find-ltms-node ltms id)
                  (let ((fresh (make-ltms-node id)))
                    (vector-push-extend fresh (ltms-node-vector ltms))
                    (setf (gethash id (ltms-nodes ltms)) fresh)))))
    (when premise (setf (ltms-node-premise-p node) t))
    (when assumption (setf (ltms-node-assumption-p node) t))
    node))

(defun node-truth (ltms id)
  (let ((node (find-ltms-node ltms id)))
    (if node (ltms-node-truth node) :unknown)))

(defun normalize-literal (ltms lit)
  "Normalize literal (:pos id) / (:neg id) / (+ id) / (- id) into (sign . ltms-node)."
  (destructuring-bind (sign id) lit
    (let ((norm-sign (case sign
                       ((:pos +) :pos)
                       ((:neg -) :neg)
                       (otherwise (error "Invalid literal sign ~S; expected :pos, :neg, + or -." sign)))))
      (cons norm-sign (ensure-ltms-node ltms id)))))

(defun add-clause (ltms literals &key id mnemonic rule-name (enabled t) nogood)
  "Add a disjunction of signed literals to LTMS."
  (let* ((seen (make-hash-table :test 'equal))
         (norm '()))
    (dolist (lit literals)
      (let* ((pair (if (typep (cdr lit) 'ltms-node) lit (normalize-literal ltms lit)))
             (key (cons (car pair) (ltms-node-id (cdr pair)))))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push pair norm))))
    (let* ((ordered (nreverse norm))
           (clause (%make-ltms-clause :id (or id (format nil "c~D" (length (ltms-clauses ltms))))
                                      :literals ordered
                                      :mnemonic mnemonic
                                      :rule-name rule-name
                                      :enabled-p (and enabled t)
                                      :nogood-p (and nogood t))))
      (dolist (lit ordered)
        (if (eq (car lit) :pos)
            (push clause (ltms-node-pos-clauses (cdr lit)))
            (push clause (ltms-node-neg-clauses (cdr lit)))))
      (vector-push-extend clause (ltms-clauses ltms))
      clause)))

(defun assert-true (ltms id &key mnemonic (premise t) assumption)
  (ensure-ltms-node ltms id :premise premise :assumption assumption)
  (add-clause ltms (list (list :pos id)) :mnemonic (or mnemonic (format nil "premise:~A" id))))

(defun assert-false (ltms id &key mnemonic (premise t) assumption)
  (ensure-ltms-node ltms id :premise premise :assumption assumption)
  (add-clause ltms (list (list :neg id)) :mnemonic (or mnemonic (format nil "negated:~A" id))))

(defun add-implication (ltms antecedent-ids consequent-id &key out-antecedents mnemonic rule-name)
  "Add Horn/defeasible clause: (and antecedents (not out-antecedents)) => consequent.
Clausal form: (or (not a1) ... (not an) o1 ... ok consequent)."
  (add-clause ltms
              (append (mapcar (lambda (a) (list :neg a)) antecedent-ids)
                      (mapcar (lambda (o) (list :pos o)) out-antecedents)
                      (list (list :pos consequent-id)))
              :mnemonic (or mnemonic rule-name (format nil "implies:~A" consequent-id))
              :rule-name rule-name))

(defun add-at-most-one (ltms ids &key mnemonic)
  "Pairwise mutual exclusion: at most one of IDS may be :true."
  (let ((unique (remove-duplicates ids :test #'string= :from-end t))
        (clauses '()))
    (loop for (a . rest) on unique
          do (dolist (b rest)
               (push (add-clause ltms (list (list :neg a) (list :neg b))
                                 :mnemonic (or mnemonic (format nil "mutex:~A:~A" a b)))
                     clauses)))
    (nreverse clauses)))

(defun add-one-of (ltms ids &key mnemonic)
  "Choice constraint: exactly one of IDS must be :true (at-least-one + at-most-one)."
  (let ((unique (remove-duplicates ids :test #'string= :from-end t)))
    (cons (add-clause ltms (mapcar (lambda (id) (list :pos id)) unique)
                      :mnemonic (or mnemonic "one-of"))
          (add-at-most-one ltms unique :mnemonic mnemonic))))

;;; Literal evaluation & culprit tracing

(defun literal-state (lit)
  "Return :satisfied, :falsified, or :open for (sign . node)."
  (let ((sign (car lit))
        (truth (ltms-node-truth (cdr lit))))
    (cond ((eq truth :unknown) :open)
          ((eq truth :contradictory) :falsified)
          ((or (and (eq sign :pos) (eq truth :true))
               (and (eq sign :neg) (eq truth :false)))
           :satisfied)
          (t :falsified))))

(defun collect-culprits-from-node (node visited culprits)
  "Walk support-clause antecedents backward from NODE to collect root premises/assumptions."
  (unless (gethash node visited)
    (setf (gethash node visited) t)
    (let ((clause (ltms-node-support-clause node)))
      (cond
        ((or (null clause) (= 1 (length (ltms-clause-literals clause))))
         (setf (gethash (ltms-node-id node) culprits) (ltms-node-truth node)))
        (t
         (let ((found-parent nil))
           (dolist (lit (ltms-clause-literals clause))
             (let ((other (cdr lit)))
               (unless (eq other node)
                 (setf found-parent t)
                 (collect-culprits-from-node other visited culprits))))
           (when (or (not found-parent) (ltms-node-premise-p node) (ltms-node-assumption-p node))
             (setf (gethash (ltms-node-id node) culprits) (ltms-node-truth node)))))))))

(defun extract-clause-culprits (clause &optional extra-node)
  "Return (values sorted-culprit-ids culprit-truth-alist) for a violated CLAUSE."
  (let ((visited (make-hash-table :test 'eq))
        (culprits (make-hash-table :test 'equal)))
    (dolist (lit (ltms-clause-literals clause))
      (collect-culprits-from-node (cdr lit) visited culprits))
    (when extra-node
      (collect-culprits-from-node extra-node visited culprits))
    (let ((ids (sort (alexandria:hash-table-keys culprits) #'string<)))
      (values ids (mapcar (lambda (id) (cons id (gethash id culprits))) ids)))))

(defun record-contradiction (ltms clause &optional conflicting-node)
  (multiple-value-bind (culprit-ids culprit-alist) (extract-clause-culprits clause conflicting-node)
    (let* ((nogood-lits
             (loop for (id . truth) in culprit-alist
                   collect (list (if (eq truth :false) :pos :neg) id)))
           (ng-key (format nil "~{~A~^|~}"
                           (mapcar (lambda (l) (format nil "~A:~A" (first l) (second l))) nogood-lits)))
           (mnemonic (or (ltms-clause-mnemonic clause) (ltms-clause-id clause)))
           (summary (format nil "Contradiction (~A): retract at least one of [~{~A~^, ~}]"
                            mnemonic culprit-ids))
           (existing (gethash ng-key (ltms-nogood-keys ltms))))
      (unless existing
        (let* ((nogood (when nogood-lits
                         (%make-ltms-clause
                          :id (format nil "ng~D" (1+ (length (ltms-nogoods-list ltms))))
                          :literals (mapcar (lambda (l) (normalize-literal ltms l)) nogood-lits)
                          :mnemonic (format nil "nogood:~A" mnemonic)
                          :enabled-p t
                          :nogood-p t)))
               (contradiction (make-ltms-contradiction
                               :clause clause
                               :culprits culprit-ids
                               :nogood nogood
                               :summary summary)))
          (setf (gethash ng-key (ltms-nogood-keys ltms)) contradiction)
          (when nogood (push nogood (ltms-nogoods-list ltms)))
          (push contradiction (ltms-contradictions-list ltms)))))))

;;; Boolean Constraint Propagation (Unit Propagation)

(defun propagate (ltms)
  "Reset derived truth values and run full unit propagation (BCP) to fixpoint.
Returns (values contradictions nogoods)."
  (setf (ltms-contradictions-list ltms) '()
        (ltms-nogoods-list ltms) '())
  (clrhash (ltms-nogood-keys ltms))
  (loop for node across (ltms-node-vector ltms)
        do (setf (ltms-node-truth node) :unknown
                 (ltms-node-support-clause node) nil))
  (let ((queue '())
        (in-queue (make-hash-table :test 'eq)))
    (flet ((enqueue (clause)
             (when (and (ltms-clause-enabled-p clause)
                        (not (ltms-clause-nogood-p clause))
                        (not (gethash clause in-queue)))
               (setf (gethash clause in-queue) t)
               (push clause queue))))
      (loop for clause across (ltms-clauses ltms)
            do (enqueue clause))
      (loop while queue
            do (let ((clause (pop queue)))
                 (remhash clause in-queue)
                 (let ((satisfied nil)
                       (open-count 0)
                       (last-open nil))
                   (dolist (lit (ltms-clause-literals clause))
                     (ecase (literal-state lit)
                       (:satisfied (setf satisfied t) (return))
                       (:open (incf open-count) (setf last-open lit))
                       (:falsified nil)))
                   (unless satisfied
                     (cond
                       ;; Zero non-falsified literals -> contradiction!
                       ((zerop open-count)
                        (record-contradiction ltms clause)
                        (dolist (lit (ltms-clause-literals clause))
                          (let ((n (cdr lit)))
                            (when (and (= 1 (length (ltms-clause-literals clause)))
                                       (not (eq (ltms-node-truth n) :unknown)))
                              (setf (ltms-node-truth n) :contradictory)))))
                       ;; Unit clause -> force last-open literal true!
                       ((= 1 open-count)
                        (let* ((sign (car last-open))
                               (node (cdr last-open))
                               (target-truth (if (eq sign :pos) :true :false)))
                          (cond
                            ((eq (ltms-node-truth node) :unknown)
                             (setf (ltms-node-truth node) target-truth
                                   (ltms-node-support-clause node) clause)
                             ;; Only clauses where this assignment falsifies a literal can become unit/violated.
                             (dolist (dep (if (eq target-truth :true)
                                              (ltms-node-neg-clauses node)
                                              (ltms-node-pos-clauses node)))
                               (enqueue dep)))
                            ((not (eq (ltms-node-truth node) target-truth))
                             (record-contradiction ltms clause node)
                             (setf (ltms-node-truth node) :contradictory))))))))))))
  (values (ltms-contradictions ltms) (ltms-nogoods ltms)))

(defun ltms-contradictions (ltms)
  (reverse (ltms-contradictions-list ltms)))

(defun ltms-nogoods (ltms)
  (reverse (ltms-nogoods-list ltms)))

(defun culprit-premises (ltms contradiction)
  (declare (ignore ltms))
  (contradiction-culprits contradiction))

(defun explain-ltms-node (ltms id)
  "Return a structured JSON explanation object for node ID in LTMS."
  (let ((node (find-ltms-node ltms id)))
    (if (null node)
        (json-object "id" id "truth" "unknown" "mnemonic" 'null "supporters" (vector))
        (let* ((clause (ltms-node-support-clause node))
               (supporters
                 (when clause
                   (loop for lit in (ltms-clause-literals clause)
                         unless (eq (cdr lit) node)
                           collect (json-object "id" (ltms-node-id (cdr lit))
                                                "truth" (vocab-string (ltms-node-truth (cdr lit))))))))
          (json-object "id" id
                       "truth" (vocab-string (ltms-node-truth node))
                       "mnemonic" (if (and clause (ltms-clause-mnemonic clause))
                                      (ltms-clause-mnemonic clause)
                                      'null)
                       "supporters" (coerce supporters 'vector))))))
