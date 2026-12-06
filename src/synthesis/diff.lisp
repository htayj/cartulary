(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(diff-synthesis suggest-merge conflict-components)))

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
  "→ (values promoted demoted operator-changed demoted-source-qids). In operator_changed, a side with
no explicit derivation reads \"inherited\" when an inheriting derivation carries the entity there."
  (let ((in-a (source-derivations a-wm))
        (in-b (source-derivations b-wm))
        (inherited-a (inherited-source-qids a-wm))
        (inherited-b (inherited-source-qids b-wm))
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
                (t (flet ((label (operator inherited)
                            (if (and (null operator) (gethash source inherited))
                                "inherited"
                                (json-operator operator))))
                     (push (json-object "source_entity" source "from_operator" (label from inherited-a)
                                        "to_operator" (label to inherited-b))
                           changed)))))))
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
Carried: resolved entries A had already resolved. Newly resolved: the rest of resolved.
Introduced: open in B but not open in A. Still open: open in both."
  (let* ((a (conflict-entries a-wm)) (b (conflict-entries b-wm))
         (open-a (loop for (key nil open) in a when open collect key))
         (resolved-a (loop for (key nil open) in a unless open collect key))
         (all-b (mapcar #'first b)))
    (flet ((collect-from (entries predicate)
             (sorted-vector (loop for entry in entries when (funcall predicate entry) collect entry)
                            (lambda (entry) (format nil "~A ~A" (gethash "family" (second entry))
                                                    (first entry))))))
      (let ((resolved (append (loop for entry in b unless (third entry) collect entry)
                              (loop for entry in a
                                    when (and (third entry) (not (member (first entry) all-b :test #'string=)))
                                      collect entry))))
        (flet ((objects (entries) (map 'vector #'second entries))
               (carried-p (entry) (member (first entry) resolved-a :test #'string=)))
          (json-object "resolved" (objects (collect-from resolved #'identity))
                       "newly_resolved" (objects (collect-from resolved (lambda (entry) (not (carried-p entry)))))
                       "carried" (objects (collect-from resolved #'carried-p))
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

;;; suggest_merge: open invariant conflicts as connected components of the undirected graph over
;;; invariant QIDs, each with an apply_derivation skeleton that clears it.

(defun conflict-kind-name (family)
  (if (eq family :cardinality-sharing) "sharing-x-geometry" (vocab-string family)))

(defun axiom-family (family)
  "Family of a new axiom settling conflicts of FAMILY: a control authority settles sharing × geometry."
  (if (eq family :cardinality-sharing) :geometry-authority family))

(defun axiom-partner-family (family)
  "Family whose foreign invariants pair with a new axiom of FAMILY."
  (if (eq family :geometry-authority) :cardinality-sharing family))

(defun conflict-components (wm)
  "→ list of plists (:family :invariants :conflicts) over WM's open invariant conflicts; invariants
are effective-invariant structs sorted by QID, and components are ordered by their first QID."
  (let ((parent (make-hash-table :test 'equal))
        (groups (make-hash-table :test 'equal))
        (open (remove-if #'fourth (invariant-conflicts wm))))
    (labels ((root (qid)
               (let ((up (gethash qid parent qid)))
                 (if (string= up qid) qid (setf (gethash qid parent) (root up))))))
      (loop for (nil a b) in open
            do (let ((ra (root (effective-invariant-qid a))) (rb (root (effective-invariant-qid b))))
                 (unless (string= ra rb)
                   (setf (gethash (max-id ra rb) parent) (min-id ra rb)))))
      (dolist (conflict open)
        (push conflict (gethash (root (effective-invariant-qid (second conflict))) groups)))
      (sort (loop for conflicts being the hash-values of groups
                  collect (list :family (first (first conflicts))
                                :invariants (sort (remove-duplicates (loop for (nil a b) in conflicts collect a collect b)
                                                                     :key #'effective-invariant-qid :test #'string=)
                                                  #'string< :key #'effective-invariant-qid)
                                :conflicts (reverse conflicts)))
            #'string< :key (lambda (component) (effective-invariant-qid (first (getf component :invariants))))))))

(defun invariant-source-qids (wm invariant)
  "Imported entities behind INVARIANT's targets: the sources an inherited invariant comes from, or
every source of the derivation creating an own axiom's target."
  (let ((qid (effective-invariant-qid invariant)))
    (loop for target in (effective-invariant-targets invariant)
          append (if (own-qid-p wm target)
                     (loop for derivation in (deriving-derivations wm target)
                           for sources = (derivation-source-qids derivation)
                           append (or (and (not (own-qid-p wm qid))
                                           (remove-if-not (lambda (source)
                                                            (member qid (inherited-invariant-qids wm source) :test #'string=))
                                                          sources))
                                      (copy-list sources)))
                     (list target)))))

(defun fresh-slug (wm base used)
  "BASE, or BASE-N, naming no entity of WM and not yet in USED."
  (let ((base (subseq base 0 (min (length base) 120))))
    (loop for n from 1
          for slug = (if (= n 1) base (format nil "~A-~D" base n))
          unless (or (gethash (make-qid (wm-cluster-id wm) slug) (wm-entities wm)) (gethash slug used))
            do (setf (gethash slug used) t)
               (return slug))))

(defun component-resolves (wm component components family)
  "Every component invariant, plus each foreign invariant outside other open components that a new
axiom of FAMILY would otherwise conflict with."
  (let ((elsewhere (loop for other in components
                         unless (eq other component)
                           append (mapcar #'effective-invariant-qid (getf other :invariants))))
        (partner (axiom-partner-family family)))
    (sort (remove-duplicates
           (append (mapcar #'effective-invariant-qid (getf component :invariants))
                   (loop for invariant in (effective-invariants wm)
                         for qid = (effective-invariant-qid invariant)
                         when (and (eq partner (effective-invariant-family invariant))
                                   (not (own-qid-p wm qid))
                                   (not (member qid elsewhere :test #'string=)))
                           collect qid))
           :test #'string=)
          #'string<)))

(defun component-json (wm component components used)
  (let* ((family (getf component :family))
         (kind (conflict-kind-name family))
         (invariants (getf component :invariants))
         (qids (mapcar #'effective-invariant-qid invariants))
         (id (format nil "~A:~A" kind (first qids)))
         (sources (sort (remove-duplicates (or (loop for invariant in invariants
                                                     append (invariant-source-qids wm invariant))
                                               (remove-if (lambda (qid) (own-qid-p wm qid)) qids))
                                           :test #'string=)
                        #'string<))
         (merge-p (and (eq family :dispatch-order) (>= (length sources) 2)))
         (target-slug (fresh-slug wm (format nil "~:[bridge~;merged~]-~A" merge-p kind) used))
         (axiom-slug (fresh-slug wm (format nil "inv-~A" target-slug) used))
         (axiom-family (axiom-family family))
         (conflicts (getf component :conflicts))
         (skeleton (json-object
                    "synth_cluster" (wm-cluster-id wm)
                    "operator" (if merge-p "merge" "bridge-new")
                    "source_entities" (coerce sources 'vector)
                    "rationale" (format nil "suggest_merge ~A: ~D open ~A conflicts among ~D invariants."
                                        id (length conflicts) kind (length qids))
                    "target" (json-object "slug" target-slug "meta_kind" "concept"
                                          "canonical_name" (format nil "~:[Bridge~;Merged~] ~A" merge-p kind))
                    "added_invariants"
                    (vector (json-object "slug" axiom-slug
                                         "statement" (format nil "Reconciles the ~A invariants ~{~A~^, ~} on ~A."
                                                             kind qids target-slug)
                                         "invariant_family" (vocab-string axiom-family)
                                         "applies_to" (vector target-slug)
                                         "resolves" (coerce (component-resolves wm component components axiom-family)
                                                            'vector))))))
    (if merge-p
        (let* ((effective (mapcar #'effective-invariant-qid (effective-invariants wm)))
               (dormant (sort (remove-if (lambda (qid) (member qid effective :test #'string=))
                                         (inherited-invariants wm sources '()))
                              #'string<)))
          (when dormant
            (setf (gethash "dropped_invariants" skeleton) (coerce dormant 'vector))))
        (let ((connects (sort (remove-duplicates (loop for invariant in invariants
                                                       append (copy-list (effective-invariant-targets invariant)))
                                                 :test #'string=)
                              #'string<)))
          (loop for source in sources
                while (< (length connects) 2)
                unless (member source connects :test #'string=)
                  do (setf connects (append connects (list source))))
          (setf (gethash "connects" skeleton) (coerce connects 'vector))))
    (json-object "id" id
                 "families" (sorted-vector (remove-duplicates
                                            (loop for invariant in invariants
                                                  for f = (effective-invariant-family invariant)
                                                  when f collect (vocab-string f))
                                            :test #'string=))
                 "invariants" (coerce qids 'vector)
                 "conflict_count" (length conflicts)
                 "source_entities" (coerce sources 'vector)
                 "suggested_operator" (if merge-p "merge" "bridge-new")
                 "skeleton" skeleton)))

(defun suggest-merge (kb synth-cluster-id)
  "Open invariant conflicts of SYNTH-CLUSTER-ID grouped into connected components, each with a
ready-to-apply apply_derivation skeleton: a merge for dispatch-order components, a bridge-new for
sharing × geometry and lifetime components. → (:synth-cluster :open-conflict-count :components)."
  (let ((synth-cluster-id (check-cluster-id synth-cluster-id :field "synth_cluster")))
    (with-cluster-lock (kb synth-cluster-id)
      (let ((wm (state-wm (ensure-cluster-state kb synth-cluster-id))))
        (require-synthesis (wm-cluster wm))
        (let ((components (conflict-components wm))
              (used (make-hash-table :test 'equal)))
          (list :synth-cluster synth-cluster-id
                :open-conflict-count (loop for component in components sum (length (getf component :conflicts)))
                :components (map 'vector (lambda (component) (component-json wm component components used))
                                 components)))))))
