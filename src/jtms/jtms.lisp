(defpackage #:cartulary.jtms
  (:use #:cl #:cartulary.core)
  (:export
   #:jtms #:make-jtms #:jtms-from-snapshot #:gate-premise-id
   #:ensure-node #:add-fact-node #:add-justification #:add-justification-record #:add-premise
   #:set-premise #:retract-node #:disable-justification #:relabel
   #:node-in-p #:node-unknown-p #:node-label #:node-known-p #:node-permanently-retracted-p
   #:node-support-info
   #:jtms-node-count #:jtms-justification-count #:jtms-has-out-antecedents-p
   #:in-node-ids #:out-node-ids #:unknown-node-ids #:projected-status
   #:status-updates #:note-status-updates #:explain-tree))

(in-package #:cartulary.jtms)

;;; Justification-based TMS (ACTION_PLAN §2.3 + Wave B non-monotonic OUT-list).
;;; Justifications persist; labels never do.
;;; A justification supports its consequent iff every positive antecedent is IN and every
;;; OUT-antecedent is OUT.
;;; Fast path: when no link carries out-antecedents, RELABEL runs the linear least-fixpoint
;;; countdown algorithm in O(|V| + |E|).
;;; Non-monotonic path: when any link carries out-antecedents, RELABEL computes the exact
;;; 3-valued well-founded labeling (:in, :out, :unknown) via Van Gelder alternating fixpoint.

(defstruct (node (:constructor make-node (id index &optional fact)) (:copier nil))
  (id "" :type string)
  (index 0 :type fixnum)
  (fact nil)
  (status nil)
  (retracted-p nil)
  (in nil)
  (was-in nil)
  (current-label :out :type keyword)
  (support nil)
  (justifications '() :type list)
  (consequences '() :type list))

(defstruct (link (:constructor make-link (consequent antecedents out-antecedents support rule-name source enabled id))
                 (:copier nil))
  (consequent nil :type node)
  (antecedents '() :type list)
  (out-antecedents '() :type list)
  (antecedent-count 0 :type fixnum)
  (out-count 0 :type fixnum)
  (support nil)
  (rule-name nil)
  (source nil)
  (enabled t)
  (id nil))

(defclass jtms ()
  ((nodes :initform (make-hash-table :test 'equal) :reader jtms-nodes)
   (node-vector :initform (make-array 64 :adjustable t :fill-pointer 0) :reader jtms-node-vector)
   (link-vector :initform (make-array 64 :adjustable t :fill-pointer 0) :reader jtms-link-vector)
   (links-by-id :initform (make-hash-table :test 'equal) :reader jtms-links-by-id)
   (has-out-antecedents-p :initform nil :accessor jtms-has-out-antecedents-p)))

(defun make-jtms ()
  (make-instance 'jtms))

(defun jtms-node-count (jtms) (length (jtms-node-vector jtms)))
(defun jtms-justification-count (jtms) (length (jtms-link-vector jtms)))

(defun gate-premise-id (synth-revision)
  "Synthetic premise that is IN while SYNTH-REVISION's synthesis gate is ready."
  (format nil "gate:~A" (check-cluster-id synth-revision :field "synth_revision")))

(defun find-node (jtms id)
  (gethash id (jtms-nodes jtms)))

(defun require-node (jtms id)
  (or (find-node jtms id)
      (error 'fact-not-found :id id :message (format nil "~A is not a JTMS node." id))))

(defun node-known-p (jtms id)
  (and (find-node jtms id) t))

(defun ensure-node (jtms id)
  "The node for ID, created OUT with no justifications if absent."
  (or (find-node jtms id)
      (let* ((vec (jtms-node-vector jtms))
             (node (make-node id (length vec))))
        (vector-push-extend node vec)
        (setf (gethash id (jtms-nodes jtms)) node))))

(defun add-fact-node (jtms fact)
  (let ((node (ensure-node jtms (fact-id fact))))
    (setf (node-fact node) fact
          (node-status node) (fact-status fact))
    node))

(defun add-justification (jtms consequent-id antecedent-ids
                          &key id support rule-name source (enabled t) out-antecedents)
  "Justify CONSEQUENT-ID by the conjunction of ANTECEDENT-IDS (all IN) and OUT-ANTECEDENTS (all OUT)."
  (let* ((consequent (ensure-node jtms consequent-id))
         (antecedents (mapcar (lambda (antecedent-id) (ensure-node jtms antecedent-id))
                              (remove-duplicates antecedent-ids :test #'string= :from-end t)))
         (outs (mapcar (lambda (out-id) (ensure-node jtms out-id))
                       (remove-duplicates out-antecedents :test #'string= :from-end t)))
         (link (make-link consequent antecedents outs support rule-name source enabled id)))
    (setf (link-antecedent-count link) (length antecedents))
    (when outs
      (setf (jtms-has-out-antecedents-p jtms) t))
    (push link (node-justifications consequent))
    (dolist (antecedent antecedents)
      (push link (node-consequences antecedent)))
    (vector-push-extend link (jtms-link-vector jtms))
    (when id
      (setf (gethash id (jtms-links-by-id jtms)) link))
    link))

(defun justification-record-source (justification fact-node)
  (let ((detail (justification-detail justification)))
    (or (and (hash-table-p detail)
             (let ((source (gethash "source_ref" detail)))
               (and (stringp source) source)))
        (and fact-node (node-fact fact-node)
             (fact-source-ref (node-fact fact-node))))))

(defun add-justification-record (jtms justification)
  (let ((fact-node (find-node jtms (justification-fact-id justification))))
    (add-justification jtms (justification-fact-id justification)
                       (justification-antecedents justification)
                       :out-antecedents (justification-out-antecedents justification)
                       :id (justification-id justification)
                       :support (justification-support justification)
                       :rule-name (justification-rule-name justification)
                       :source (justification-record-source justification fact-node)
                       :enabled (not (justification-disabled-p justification)))))

(defun add-premise (jtms id &key (in t) (support nil))
  "A synthetic premise such as gate:<synth-rev>; IN iff its premise justification is enabled."
  (add-justification jtms id '() :support support :enabled in))

(defun premise-links (node)
  (remove-if (lambda (link) (or (link-antecedents link) (link-out-antecedents link)))
             (node-justifications node)))

;;; Labeling

(defun link-outs-clear-p (link blocked-bits)
  (declare (type simple-bit-vector blocked-bits))
  (dolist (out-node (link-out-antecedents link) t)
    (when (= 1 (sbit blocked-bits (node-index out-node)))
      (return nil))))

(defun positive-closure-bits (nodes links blocked-bits record-support-p)
  "Compute least fixpoint of enabled links whose out-antecedents are absent from BLOCKED-BITS."
  (declare (type simple-bit-vector blocked-bits))
  (let* ((n (length nodes))
         (in-bits (make-array n :element-type 'bit :initial-element 0))
         (stack '()))
    (when record-support-p
      (loop for node across nodes
            do (setf (node-support node) nil)))
    (loop for link across links
          do (setf (link-out-count link) (link-antecedent-count link))
             (when (and (link-enabled link)
                        (zerop (link-antecedent-count link))
                        (link-outs-clear-p link blocked-bits))
               (push link stack)))
    (loop while stack
          do (let* ((link (pop stack))
                    (node (link-consequent link))
                    (idx (node-index node)))
               (when (zerop (sbit in-bits idx))
                 (setf (sbit in-bits idx) 1)
                 (when record-support-p
                   (setf (node-support node) link))
                 (dolist (consequence (node-consequences node))
                   (when (and (zerop (decf (link-out-count consequence)))
                              (link-enabled consequence)
                              (link-outs-clear-p consequence blocked-bits))
                     (push consequence stack))))))
    in-bits))

(defun reset-nodes-for-relabel (nodes)
  "Snapshot prior IN state and clear current labels/supports before relabeling."
  (loop for node across nodes
        do (setf (node-was-in node) (node-in node)
                 (node-in node) nil
                 (node-current-label node) :out
                 (node-support node) nil)))

(defun collect-label-deltas (nodes)
  "Collect sorted (values went-in-ids went-out-ids) comparing current IN state to prior."
  (let ((went-in '()) (went-out '()))
    (loop for node across nodes
          unless (eq (node-in node) (node-was-in node))
            do (if (node-in node)
                   (push (node-id node) went-in)
                   (push (node-id node) went-out)))
    (values (sort went-in #'string<) (sort went-out #'string<))))

(defun relabel-well-founded (jtms)
  "3-valued well-founded labeling (:in, :out, :unknown) via Van Gelder alternating fixpoint."
  (let* ((nodes (jtms-node-vector jtms))
         (links (jtms-link-vector jtms))
         (n (length nodes)))
    (reset-nodes-for-relabel nodes)
    (let ((definitely-in (make-array n :element-type 'bit :initial-element 0))
          (possibly-in nil))
      (loop
        (setf possibly-in (positive-closure-bits nodes links definitely-in nil))
        (let ((next-in (positive-closure-bits nodes links possibly-in t)))
          (when (equal definitely-in next-in)
            (setf definitely-in next-in)
            (return))
          (setf definitely-in next-in)))
      (loop for idx below n
            for node = (aref nodes idx)
            do (cond ((= 1 (sbit definitely-in idx))
                      (setf (node-in node) t
                            (node-current-label node) :in))
                     ((= 1 (sbit possibly-in idx))
                      (setf (node-in node) nil
                            (node-current-label node) :unknown
                            (node-support node) nil))
                     (t
                      (setf (node-in node) nil
                            (node-current-label node) :out
                            (node-support node) nil)))))
    (collect-label-deltas nodes)))

(defun relabel (jtms)
  "Recompute the well-founded labeling. → (values went-in-ids went-out-ids)."
  (when (jtms-has-out-antecedents-p jtms)
    (return-from relabel (relabel-well-founded jtms)))
  (let ((nodes (jtms-node-vector jtms))
        (links (jtms-link-vector jtms))
        (stack '()))
    (reset-nodes-for-relabel nodes)
    (loop for link across links
          do (setf (link-out-count link) (link-antecedent-count link))
             (when (and (link-enabled link) (zerop (link-antecedent-count link)))
               (push link stack)))
    (loop while stack
          do (let* ((link (pop stack))
                    (node (link-consequent link)))
               (unless (node-in node)
                 (setf (node-in node) t
                       (node-current-label node) :in
                       (node-support node) link)
                 (dolist (consequence (node-consequences node))
                   (when (and (zerop (decf (link-out-count consequence)))
                              (link-enabled consequence))
                     (push consequence stack))))))
    (collect-label-deltas nodes)))

(defun node-in-p (jtms id)
  (let ((node (find-node jtms id)))
    (and node (node-in node))))

(defun node-label (jtms id)
  (let ((node (find-node jtms id)))
    (and node (node-current-label node))))

(defun node-unknown-p (jtms id)
  (let ((node (find-node jtms id)))
    (and node (eq (node-current-label node) :unknown))))

(defun node-permanently-retracted-p (jtms id)
  (let ((node (find-node jtms id)))
    (and node (node-retracted-p node) t)))

(defun node-support-info (jtms id)
  "Return (values antecedent-ids rule-name link-id support out-antecedent-ids) for the
active supporting justification of node ID, or NIL if ID has no active support."
  (let* ((node (find-node jtms id))
         (link (and node (node-support node))))
    (when link
      (values (mapcar #'node-id (link-antecedents link))
              (link-rule-name link)
              (link-id link)
              (link-support link)
              (mapcar #'node-id (link-out-antecedents link))))))

(defun fact-node-ids (jtms predicate)
  (sort (loop for node across (jtms-node-vector jtms)
              when (and (node-fact node) (funcall predicate node))
                collect (node-id node))
        #'string<))

(defun in-node-ids (jtms) (fact-node-ids jtms #'node-in))
(defun out-node-ids (jtms) (fact-node-ids jtms (complement #'node-in)))
(defun unknown-node-ids (jtms) (fact-node-ids jtms (lambda (n) (eq (node-current-label n) :unknown))))

(defun set-premise (jtms id in)
  "Enable or disable ID's premise justifications (e.g. flip gate:<rev>), then relabel.
→ (values went-in-ids went-out-ids)."
  (set-premise-without-relabel jtms id in)
  (relabel jtms))

(defun retract-node (jtms id)
  "Untell ID: disable every justification concluding it and relabel.
→ the ids of other fact nodes that cascaded IN → OUT."
  (let ((node (require-node jtms id)))
    (setf (node-retracted-p node) t)
    (dolist (link (node-justifications node))
      (setf (link-enabled link) nil))
    (multiple-value-bind (went-in went-out) (relabel jtms)
      (declare (ignore went-in))
      (remove-if (lambda (out-id)
                   (or (string= out-id id) (null (node-fact (find-node jtms out-id)))))
                 went-out))))

(defun find-link (jtms justification-id)
  (when justification-id
    (gethash justification-id (jtms-links-by-id jtms))))

(defun disable-justification (jtms justification-id)
  "Disable one justification link WITHOUT marking its consequent permanently retracted, then relabel.
→ (values consequent-fact-id went-out-fact-ids went-in-fact-ids)."
  (let ((link (or (find-link jtms justification-id)
                  (error 'not-found :kind "justification" :id justification-id
                                    :message (format nil "Justification ~A is not in the JTMS." justification-id)))))
    (setf (link-enabled link) nil)
    (multiple-value-bind (went-in went-out) (relabel jtms)
      (values (node-id (link-consequent link))
              (remove-if (lambda (out-id) (null (node-fact (find-node jtms out-id)))) went-out)
              (remove-if (lambda (in-id) (null (node-fact (find-node jtms in-id)))) went-in)))))

;;; Status projection

(defun out-cause (node memo)
  "For an OUT node: :retracted with the smallest retracted root reachable through OUT
antecedents, else :blocked when only OUT synthetic premises (gates), :unknown cycles,
or active out-antecedents defeat it."
  (multiple-value-bind (cached found) (gethash node memo)
    (when found
      (return-from out-cause (values (car cached) (cdr cached)))))
  (setf (gethash node memo) (cons :retracted nil))
  (let ((root nil) (blocked nil))
    (cond ((node-retracted-p node) (setf root (node-id node)))
          ((and (node-fact node) (notany #'link-enabled (node-justifications node)))
           (setf root (node-id node)))
          ((and (null (node-fact node)) (null (node-justifications node))) (setf blocked t))
          ((and (null (node-fact node)) (premise-links node)) (setf blocked t))
          ((eq (node-current-label node) :unknown) (setf blocked t))
          (t
           (dolist (link (node-justifications node))
             (when (link-enabled link)
               (dolist (antecedent (link-antecedents link))
                 (unless (node-in antecedent)
                   (multiple-value-bind (kind cause) (out-cause antecedent memo)
                     (case kind
                       (:retracted (when (and cause (or (null root) (string< cause root)))
                                     (setf root cause)))
                       (:blocked (setf blocked t))))))
               (when (some (lambda (out-ant) (not (eq (node-current-label out-ant) :out)))
                           (link-out-antecedents link))
                 (setf blocked t))))))
    (let ((result (if (or root (not blocked)) (cons :retracted root) (cons :blocked nil))))
      (setf (gethash node memo) result)
      (values (car result) (cdr result)))))

(defun project (node memo)
  (cond ((null (node-fact node)) (values nil nil))
        ((node-in node)
         (values (if (member (node-status node) +live-fact-statuses+)
                     (node-status node)
                     :active)
                 nil))
        (t (out-cause node memo))))

(defun projected-status (jtms id)
  "→ (values status cause) the fact's status implied by its current label."
  (project (require-node jtms id) (make-hash-table :test 'eq)))

(defun status-updates (jtms &key (retracted-at (now-timestamp)))
  "Plists for CHANGESET-UPDATE :fact-status wherever the projection differs from the
recorded status, sorted by fact id."
  (let ((memo (make-hash-table :test 'eq))
        (updates '()))
    (loop for node across (jtms-node-vector jtms)
          when (node-fact node)
            do (multiple-value-bind (status cause) (project node memo)
                 (unless (eq status (node-status node))
                   (push (append (list :fact-id (node-id node) :status status)
                                 (when (eq status :retracted) (list :retracted-at retracted-at))
                                 (when cause (list :cause cause)))
                         updates))))
    (sort updates #'string< :key #'second)))

(defun note-status-updates (jtms updates)
  "Record committed UPDATES as the nodes' current statuses."
  (dolist (update updates jtms)
    (setf (node-status (require-node jtms (getf update :fact-id))) (getf update :status))))

;;; Construction from a snapshot

(defun jtms-from-snapshot (snapshot &key gate-premises)
  "Build and label a JTMS from SNAPSHOT. GATE-PREMISES: alist (premise-id . in-p).
A fact without justification records is an implicit :source premise. A :retracted fact
whose retraction cause is itself (or absent) is a retracted root; others are recomputed."
  (let ((jtms (make-jtms)))
    (dolist (fact (snapshot-facts snapshot))
      (add-fact-node jtms fact))
    (dolist (justification (snapshot-justifications snapshot))
      (add-justification-record jtms justification))
    (loop for node across (copy-seq (jtms-node-vector jtms))
          when (and (node-fact node) (null (node-justifications node)))
            do (add-justification jtms (node-id node) '()
                                  :support :source :source (fact-source-ref (node-fact node))))
    (loop for (id . in) in gate-premises
          do (set-premise-without-relabel jtms id in))
    (loop for node across (jtms-node-vector jtms)
          for fact = (node-fact node)
          when (and fact (eq (fact-status fact) :retracted)
                    (member (fact-retraction-cause fact) (list nil (fact-id fact)) :test #'equal)
                    (some #'link-enabled (node-justifications node)))
            do (setf (node-retracted-p node) t)
               (dolist (link (node-justifications node))
                 (setf (link-enabled link) nil)))
    (relabel jtms)
    jtms))

(defun set-premise-without-relabel (jtms id in)
  (let ((node (ensure-node jtms id)))
    (if (premise-links node)
        (dolist (link (premise-links node))
          (setf (link-enabled link) (and in t)))
        (add-premise jtms id :in in))))

;;; Explanation (tool #10 tree node)

(defun displayed-link (node)
  (or (node-support node)
      (find-if #'link-enabled (node-justifications node))
      (first (node-justifications node))))

(defun json-or-null (value)
  (if value value 'null))

(defun link-mnemonic (link)
  "Human-readable justification label: rule name, support:source, or support kind."
  (when link
    (or (link-rule-name link)
        (and (link-source link)
             (if (link-support link)
                 (format nil "~A:~A" (vocab-string (link-support link)) (link-source link))
                 (link-source link)))
        (and (link-support link) (vocab-string (link-support link))))))

(defun link-sort-key (link)
  (format nil "~D|~A|~A"
          (if (link-enabled link) 0 1)
          (or (link-id link) "")
          (or (link-mnemonic link) "")))

(defun alternative-link-json (link)
  (json-object "id" (json-or-null (link-id link))
               "enabled" (if (link-enabled link) t nil)
               "support" (if (link-support link) (vocab-string (link-support link)) 'null)
               "mnemonic" (json-or-null (link-mnemonic link))
               "rule" (json-or-null (link-rule-name link))
               "source" (json-or-null (link-source link))
               "antecedents" (map 'vector #'node-id (link-antecedents link))
               "out_antecedents" (map 'vector #'node-id (link-out-antecedents link))))

(defun explain-tree (jtms id)
  "Justification tree for ID: the well-founded support of an IN node, otherwise its first
enabled justification. Cycles among OUT nodes are cut with empty antecedents."
  (let ((memo (make-hash-table :test 'eq)))
    (labels ((tree (node path)
               (let* ((link (displayed-link node))
                      (status (project node memo))
                      (others (sort (remove link (copy-list (node-justifications node)))
                                    #'string< :key #'link-sort-key)))
                 (json-object
                  "fact_id" (node-id node)
                  "status" (if status (vocab-string status) 'null)
                  "label" (vocab-string (node-current-label node))
                  "support" (if (and link (link-support link)) (vocab-string (link-support link)) 'null)
                  "mnemonic" (json-or-null (link-mnemonic link))
                  "rule" (json-or-null (and link (link-rule-name link)))
                  "source" (json-or-null (and link (link-source link)))
                  "antecedents"
                  (if (or (null link) (member node path))
                      (vector)
                      (map 'vector (lambda (antecedent) (tree antecedent (cons node path)))
                           (link-antecedents link)))
                  "out_antecedents"
                  (if (or (null link) (member node path))
                      (vector)
                      (map 'vector (lambda (out-node) (tree out-node (cons node path)))
                           (link-out-antecedents link)))
                  "alternatives" (map 'vector #'alternative-link-json others)))))
      (tree (require-node jtms id) '()))))
