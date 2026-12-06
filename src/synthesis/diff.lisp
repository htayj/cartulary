(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(diff-synthesis)))

;;; diff_synthesis: a pure function of two committed revisions. Every collection is sorted and every
;;; object is serialized with sorted keys, so two runs over the same revisions are byte-identical.

(defun sorted-vector (items &optional (key #'identity))
  (coerce (sort (copy-list items) #'string< :key key) 'vector))

(defun json-operator (operator)
  (if operator (vocab-string operator) 'null))

(defun constructive-operator-p (operator)
  (and operator (not (member operator +disposition-operators+))))

(defun weights-of (wm)
  (let ((profile (wm-active-profile wm)))
    (and profile (synthesis-profile-source-weights profile))))

(defun profile-delta (a-wm b-wm)
  (let* ((a (weights-of a-wm))
         (b (weights-of b-wm))
         (delta (json-object)))
    (dolist (id (sort (remove-duplicates (mapcar #'car (append a b)) :test #'string=) #'string<) delta)
      (let ((from (cdr (assoc id a :test #'string=)))
            (to (cdr (assoc id b :test #'string=))))
        (unless (if (and from to) (= from to) (eq from to))
          (setf (gethash id delta) (vector (or from 'null) (or to 'null))))))))

(defun source-derivations (wm)
  "Hash source QID → the live derivation of smallest lineage id that accounts for it."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (derivation (accounting-derivations wm) table)
      (dolist (source (derivation-source-qids derivation))
        (let ((current (gethash source table)))
          (when (or (null current) (string< (derivation-lineage-id derivation) (derivation-lineage-id current)))
            (setf (gethash source table) derivation)))))))

(defun diff-operators (a-wm b-wm)
  "→ (values promoted demoted operator-changed demoted-source-qids)."
  (let ((in-a (source-derivations a-wm))
        (in-b (source-derivations b-wm))
        (promoted '()) (demoted '()) (changed '()) (demoted-sources '()))
    (dolist (source (sort (remove-duplicates (append (alexandria:hash-table-keys in-a) (alexandria:hash-table-keys in-b))
                                             :test #'string=)
                          #'string<))
      (let* ((a (gethash source in-a)) (b (gethash source in-b))
             (from (and a (derivation-operator a))) (to (and b (derivation-operator b))))
        (unless (eq from to)
          (cond ((and (constructive-operator-p from) to (not (constructive-operator-p to)))
                 (push source demoted-sources)
                 (push (json-object "source_entity" source "from_operator" (json-operator from)
                                    "to_operator" (json-operator to)
                                    "by" (sorted-vector (derivation-by-qids b)))
                       demoted))
                ((and (constructive-operator-p to) (not (constructive-operator-p from)))
                 (push (json-object "source_entity" source "from_operator" (json-operator from)
                                    "to_operator" (json-operator to)
                                    "target_entities" (sorted-vector (derivation-target-qids b))
                                    "derivation_lineage_id" (derivation-lineage-id b))
                       promoted))
                (t (push (json-object "source_entity" source "from_operator" (json-operator from)
                                      "to_operator" (json-operator to))
                         changed))))))
    (values (coerce (nreverse promoted) 'vector) (coerce (nreverse demoted) 'vector)
            (coerce (nreverse changed) 'vector) demoted-sources)))

(defun synthesis-target-qids (wm)
  "QIDs of the entities live derivations of WM create, excluding added invariants."
  (remove-duplicates (loop for derivation in (accounting-derivations wm)
                           append (copy-list (derivation-target-qids derivation)))
                     :test #'string=))

(defun diff-targets (a-wm b-wm)
  "→ (values added removed) QID vectors; targets match by slug."
  (let ((a (synthesis-target-qids a-wm)) (b (synthesis-target-qids b-wm)))
    (flet ((absent-from (qids others)
             (remove-if (lambda (qid) (member (qid-slug qid) others :key #'qid-slug :test #'string=)) qids)))
      (values (sorted-vector (absent-from b a)) (sorted-vector (absent-from a b))))))

(defun normalized-qid (wm qid)
  "QID, or #slug when it lives in WM's own cluster, so entities compare across revisions."
  (if (own-qid-p wm qid) (format nil "#~A" (qid-slug qid)) qid))

(defun diff-invariants (a-wm b-wm)
  (flet ((keyed (wm)
           (let ((table (make-hash-table :test 'equal)))
             (dolist (invariant (effective-invariants wm) table)
               (setf (gethash (normalized-qid wm (effective-invariant-qid invariant)) table)
                     (effective-invariant-qid invariant))))))
    (let ((a (keyed a-wm)) (b (keyed b-wm)) (added '()) (dropped '()) (unchanged 0))
      (maphash (lambda (key qid) (if (gethash key a) (incf unchanged) (push qid added))) b)
      (maphash (lambda (key qid) (unless (gethash key b) (push qid dropped))) a)
      (json-object "added" (sorted-vector added) "dropped" (sorted-vector dropped) "unchanged_count" unchanged))))

(defun conflict-entries (wm)
  "List of (key json-object open-p) for every invariant conflict of WM, resolved or not."
  (loop for (family a b resolution) in (invariant-conflicts wm)
        for qids = (sort (list (effective-invariant-qid a) (effective-invariant-qid b)) #'string<)
        collect (list (format nil "~(~A~) ~{~A~^ ~}" family (mapcar (lambda (qid) (normalized-qid wm qid)) qids))
                      (json-object "family" (vocab-string family) "invariants" (coerce qids 'vector)
                                   "resolution" (or resolution 'null))
                      (null resolution))))

(defun diff-conflicts (a-wm b-wm)
  "Resolved: every conflict B closes with a resolves axiom, plus A's open ones B no longer has.
Introduced: open in B but not open in A. Still open: open in both."
  (let* ((a (conflict-entries a-wm)) (b (conflict-entries b-wm))
         (open-a (loop for (key nil open) in a when open collect key))
         (all-b (mapcar #'first b)))
    (flet ((collect-from (entries predicate)
             (sorted-vector (loop for entry in entries when (funcall predicate entry) collect entry)
                            (lambda (entry) (format nil "~A ~A" (gethash "family" (second entry))
                                                    (first entry))))))
      (let ((resolved (append (loop for entry in b unless (third entry) collect entry)
                              (loop for entry in a
                                    when (and (third entry) (not (member (first entry) all-b :test #'string=)))
                                      collect entry))))
        (flet ((objects (entries) (map 'vector #'second entries)))
          (json-object "resolved" (objects (collect-from resolved #'identity))
                       "introduced" (objects (collect-from b (lambda (entry)
                                                               (and (third entry) (not (member (first entry) open-a :test #'string=))))))
                       "still_open" (objects (collect-from b (lambda (entry)
                                                               (and (third entry) (member (first entry) open-a :test #'string=)))))))))))

(defun diff-unaccounted (a-wm b-wm)
  (let ((b (unaccounted-source-entities b-wm)))
    (json-object "rev_a" (length (unaccounted-source-entities a-wm))
                 "rev_b" (length b)
                 "rev_b_list" (sorted-vector (mapcar #'entity-qid b)))))

(defun diff-synthesis (kb rev-a rev-b)
  "Structured difference between two revisions of one synthesis, from REV-A to REV-B.
→ (:profile-delta :promoted :demoted :operator-changed :added-targets :removed-targets :invariants
   :conflicts :unaccounted :impacted-design-entities)."
  (let ((rev-a (check-cluster-id rev-a :field "rev_a"))
        (rev-b (check-cluster-id rev-b :field "rev_b")))
    (unless (and (cluster-id-revision rev-a) (cluster-id-revision rev-b)
                 (string= (cluster-id-base rev-a) (cluster-id-base rev-b)))
      (invalid "rev_b" "~A and ~A are not revisions of the same synthesis." rev-a rev-b))
    (let ((changes
            (with-cluster-lock (kb (min-id rev-a rev-b))
              (with-cluster-lock (kb (max-id rev-a rev-b))
                (let ((a (state-wm (ensure-cluster-state kb rev-a)))
                      (b (state-wm (ensure-cluster-state kb rev-b))))
                  (require-synthesis (wm-cluster a))
                  (require-synthesis (wm-cluster b))
                  (multiple-value-bind (promoted demoted changed demoted-sources) (diff-operators a b)
                    (multiple-value-bind (added removed) (diff-targets a b)
                      (list :profile-delta (profile-delta a b)
                            :promoted promoted :demoted demoted :operator-changed changed
                            :added-targets added :removed-targets removed
                            :invariants (diff-invariants a b)
                            :conflicts (diff-conflicts a b)
                            :unaccounted (diff-unaccounted a b)
                            :target-changes (synthesis-target-changes a b demoted-sources)))))))))
      (let ((target-changes (getf changes :target-changes)))
        (remf changes :target-changes)
        (append changes
                (list :impacted-design-entities (impacted-design-entities kb rev-a target-changes)))))))

(defun min-id (a b) (if (string< a b) a b))
(defun max-id (a b) (if (string< a b) b a))
