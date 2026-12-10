(in-package #:cartulary.engine)

;;; Layer 2 rule pack. Every rule reads the synthesis cluster's wm-index and the indexes of
;;; its imported source catalogs; nothing here is persisted.

(defmethod rule-packs append ((cluster synthesis-cluster))
  '(:synthesis))

(alexandria:define-constant +inheriting-operators+ '(:borrow :adapt :merge :rename :split) :test #'equal
  :documentation "Operators whose targets inherit their sources' invariants and relations.")

(alexandria:define-constant +disposition-operators+ '(:subsumed :defer :drop) :test #'equal)

(alexandria:define-constant +promotion-alignment-rels+ '(:equivalent-role :partial-analog :subsumes) :test #'equal)

(alexandria:define-constant +synthesis-gate-finding-kinds+
    '(:unaccounted-source-entity :unaligned-homonym :invariant-conflict :stale-derivation)
  :test #'equal)

(defparameter +weight-inversion-margin+ 0.2
  "A derivation is weight-inverted when an aligned counterpart's source outweighs its own by more than this.")

(defparameter *homonym-head-terms*
  '("frame" "window" "pane" "buffer" "group" "session" "terminal")
  "Head nouns that make two concepts of different sources a homonym even when their full names differ.")

(defun source-catalog-imports (wm)
  "wm-indexes of WM's imported source catalogs, sorted by cluster id."
  (remove-if-not (lambda (imported) (source-catalog-cluster-p (wm-cluster imported)))
                 (wm-imported-indexes wm)))

(defun accounting-derivations (wm)
  "Derivations that still dispose of their sources: active or awaiting review, not superseded."
  (sort (remove-if-not (lambda (derivation) (member (derivation-status derivation) '(:active :stale-needs-review)))
                       (alexandria:hash-table-values (wm-derivations wm)))
        #'string< :key #'derivation-id))

(defun deriving-derivations (wm qid)
  "Accounting derivations that create QID as a target or an added invariant."
  (remove-if-not (lambda (derivation)
                   (or (member qid (derivation-target-qids derivation) :test #'string=)
                       (member qid (derivation-added-invariant-qids derivation) :test #'string=)))
                 (accounting-derivations wm)))

;;; Homonyms

(defun homonym-terms (entity)
  (let* ((slug (entity-slug entity))
         (head (subseq slug (1+ (or (position-if (lambda (char) (find char "-_./*+=!?")) slug :from-end t) -1))))
         (terms (remove "" (list (normalize-term slug) (normalize-term (or (entity-canonical-name entity) "")))
                        :test #'string=)))
    (remove-duplicates (if (and (eq :concept (entity-meta-kind entity))
                                (member head *homonym-head-terms* :test #'string=))
                           (cons head terms)
                           terms)
                       :test #'string=)))

(define-finding-rule unaligned-homonyms (wm :pack :synthesis)
  "Same-meta-kind entities of two imported catalogs sharing a name, or concepts sharing a watched head noun,
with no alignment."
  (let ((by-term (make-hash-table :test 'equal))
        (pairs (make-hash-table :test 'equal))
        (findings '()))
    (dolist (imported (source-catalog-imports wm))
      (loop for entity being the hash-values of (wm-entities imported)
            unless (entity-stub-p entity)
              do (dolist (term (homonym-terms entity))
                   (push entity (gethash (cons term (entity-meta-kind entity)) by-term)))))
    (dolist (key (sort (alexandria:hash-table-keys by-term) #'string<
                       :key (lambda (key) (format nil "~A ~A" (car key) (cdr key)))))
      (let ((entities (gethash key by-term)))
        (loop for (a . rest) on entities
              do (dolist (b rest)
                   (unless (string= (entity-cluster-id a) (entity-cluster-id b))
                     (let* ((left (if (string< (entity-qid a) (entity-qid b)) a b))
                            (right (if (eq left a) b a))
                            (pair (pair-key (entity-qid left) (entity-qid right))))
                       (unless (or (gethash pair pairs) (wm-alignments-between wm (entity-qid left) (entity-qid right)))
                         (setf (gethash pair pairs) t)
                         (push (make-finding* :unaligned-homonym (wm-cluster-id wm)
                                              (list (entity-qid left) (entity-qid right))
                                              :detail (json-object "term" (car key)))
                               findings))))))))
    findings))

;;; Conservation: every non-stub imported entity is disposed of

(defun inherited-invariant-qids (wm source-qid)
  (alexandria:when-let ((imported (wm-imported wm (qid-cluster-id source-qid))))
    (mapcar #'invariant-info-qid (wm-invariants-for imported source-qid))))

(defun inherited-source-qids (wm)
  "Hash set of imported invariants and relations a live inheriting derivation carries over from its
sources, less the invariants it drops."
  (let ((inherited (make-hash-table :test 'equal)))
    (dolist (derivation (accounting-derivations wm) inherited)
      (when (member (derivation-operator derivation) +inheriting-operators+)
        (dolist (source (derivation-source-qids derivation))
          (dolist (invariant (inherited-invariant-qids wm source))
            (unless (member invariant (derivation-dropped-invariant-qids derivation) :test #'string=)
              (setf (gethash invariant inherited) t)))
          (alexandria:when-let ((imported (wm-imported wm (qid-cluster-id source))))
            (dolist (info (wm-relations imported))
              (when (or (equal source (relation-info-domain info)) (equal source (relation-info-range info)))
                (setf (gethash (relation-info-qid info) inherited) t)))))))))

(defun accounted-source-qids (wm)
  "Hash set of imported QIDs a live derivation accounts for: its sources, their inherited invariants
and relations under an inheriting operator, and invariants it drops explicitly."
  (let ((accounted (inherited-source-qids wm)))
    (dolist (derivation (accounting-derivations wm) accounted)
      (dolist (qid (append (derivation-dropped-invariant-qids derivation) (derivation-source-qids derivation)))
        (setf (gethash qid accounted) t)))))

(defun unaccounted-source-entities (wm)
  "Non-stub entities of imported catalogs no live derivation accounts for, sorted by QID."
  (let ((accounted (accounted-source-qids wm)))
    (loop for imported in (source-catalog-imports wm)
          append (sort (loop for entity being the hash-values of (wm-entities imported)
                             unless (or (entity-stub-p entity) (gethash (entity-qid entity) accounted))
                               collect entity)
                       #'string< :key #'entity-qid))))

(define-finding-rule unaccounted-source-entities (wm :pack :synthesis)
  "The conservation law: no imported entity may be silently omitted."
  (mapcar (lambda (entity)
            (make-finding* :unaccounted-source-entity (wm-cluster-id wm) (list (entity-qid entity))
                           :detail (json-object "source_cluster" (entity-cluster-id entity)
                                                "meta_kind" (vocab-string (entity-meta-kind entity)))))
          (unaccounted-source-entities wm)))

;;; Effective invariants and conflicts

(defstruct (effective-invariant (:copier nil))
  (qid "" :type string)
  (family nil)
  (origin "" :type string)
  (targets '() :type list))

(defun own-defined-entity (wm qid)
  (let ((entity (gethash qid (wm-entities wm))))
    (and entity (not (entity-stub-p entity)) entity)))

(defun effective-invariants (wm)
  "Invariants in force on the synthesis targets: imported ones inherited through live
inherits-invariant facts, and the synthesis cluster's own invariants that apply to a target."
  (wm-memo wm :effective-invariants
           (lambda ()
             (let ((by-qid (make-hash-table :test 'equal)))
               (flet ((note (qid family target)
                        (let ((info (or (gethash qid by-qid)
                                        (setf (gethash qid by-qid)
                                              (make-effective-invariant :qid qid :family family
                                                                        :origin (qid-cluster-id qid))))))
                          (pushnew target (effective-invariant-targets info) :test #'string=))))
                 (dolist (fact (wm-facts-with-predicate wm "inherits-invariant"))
                   (let* ((qid (object-qid (fact-object fact)))
                          (imported (and qid (wm-imported wm (qid-cluster-id qid))))
                          (info (and imported (find qid (wm-invariants imported) :key #'invariant-info-qid
                                                                                 :test #'string=))))
                     (when info
                       (note qid (invariant-info-family info) (fact-subject fact)))))
                 (dolist (fact (wm-facts-with-predicate wm "applies-to"))
                   (let* ((subject (fact-subject fact))
                          (ent (own-defined-entity wm subject)))
                     (when (and ent
                                (eq :invariant (entity-meta-kind ent))
                                (object-qid (fact-object fact)))
                       (note subject (vocab-or-nil 'invariant-family (wm-first-value wm subject "invariant-family"))
                             (object-qid (fact-object fact)))))))
               (sort (alexandria:hash-table-values by-qid) #'string< :key #'effective-invariant-qid)))))

(defun resolution-axioms (wm)
  "Alist (axiom-qid . resolved-qids) from live resolves facts."
  (let ((axioms '()))
    (dolist (fact (wm-facts-with-predicate wm "resolves"))
      (let ((entry (or (assoc (fact-subject fact) axioms :test #'string=)
                       (car (push (list (fact-subject fact)) axioms)))))
        (alexandria:when-let ((qid (object-qid (fact-object fact))))
          (pushnew qid (cdr entry) :test #'string=))))
    axioms))

(defun pair-resolution (axioms a b)
  "The axiom resolving A and B together, or the one of them that is itself an axiom resolving the other."
  (flet ((resolves-p (axiom qid) (member qid (cdr axiom) :test #'string=)))
    (car (find-if (lambda (axiom)
                    (or (and (resolves-p axiom a) (resolves-p axiom b))
                        (and (string= (car axiom) a) (resolves-p axiom b))
                        (and (string= (car axiom) b) (resolves-p axiom a))))
                  axioms))))

(defun conflict-pairs (invariants)
  "→ list of (family a b): cross-source sharing × geometry-authority pairs, and cross-source pairs
within dispatch-order and within lifetime-decoupling."
  (flet ((of (family) (remove family invariants :key #'effective-invariant-family :test-not #'eq))
         (cross-p (a b) (string/= (effective-invariant-origin a) (effective-invariant-origin b))))
    (append
     (loop for sharing in (of :cardinality-sharing)
           append (loop for authority in (of :geometry-authority)
                        when (cross-p sharing authority)
                          collect (list :cardinality-sharing sharing authority)))
     (loop for family in '(:dispatch-order :lifetime-decoupling)
           append (loop for (a . rest) on (of family)
                        append (loop for b in rest
                                     when (cross-p a b) collect (list family a b)))))))

(defun invariant-conflicts (wm)
  "→ list of (family a b resolution-or-nil) over the effective invariants, sorted."
  (let ((axioms (resolution-axioms wm)))
    (sort (mapcar (lambda (conflict)
                    (destructuring-bind (family a b) conflict
                      (list family a b (pair-resolution axioms (effective-invariant-qid a) (effective-invariant-qid b)))))
                  (conflict-pairs (effective-invariants wm)))
          #'string< :key (lambda (conflict)
                           (format nil "~A ~A ~A" (first conflict)
                                   (effective-invariant-qid (second conflict)) (effective-invariant-qid (third conflict)))))))

(define-finding-rule unresolved-invariant-conflicts (wm :pack :synthesis)
  "Cross-source invariants in tension with no resolves axiom covering both."
  (loop for (family a b resolution) in (invariant-conflicts wm)
        unless resolution
          collect (make-finding* :invariant-conflict (wm-cluster-id wm)
                                 (sort (list (effective-invariant-qid a) (effective-invariant-qid b)) #'string<)
                                 :detail (json-object
                                          "family" (vocab-string family)
                                          "families" (vector (vocab-string (effective-invariant-family a))
                                                             (vocab-string (effective-invariant-family b)))
                                          "targets" (coerce (sort (remove-duplicates
                                                                   (append (effective-invariant-targets a)
                                                                           (effective-invariant-targets b))
                                                                   :test #'string=)
                                                                  #'string<)
                                                            'vector)))))

(defmethod cluster-extra-contradictions ((cluster synthesis-cluster) wm jtms)
  (loop for (nil a b resolution) in (invariant-conflicts wm)
        unless resolution
          append (let* ((qa (effective-invariant-qid a))
                        (qb (effective-invariant-qid b))
                        (fa (invariant-establishing-fact-ids wm qa))
                        (fb (invariant-establishing-fact-ids wm qb))
                        (all-ids (remove-duplicates (append fa fb) :test #'string=))
                        (pairs (loop for x in fa append (loop for y in fb collect (cons x y))))
                        (subjects (sort (list qa qb) #'string<)))
                   (when pairs
                     (list (run-conflict-ltms wm jtms :invariant-conflict
                                              (format nil "invariant-conflict:~A:~A" (first subjects) (second subjects))
                                              subjects nil all-ids pairs))))))

;;; Preference weights: stale derivations, inversions and promotions

(defun profile-weight (profile cluster-id)
  "The source weight of CLUSTER-ID, or NIL when it is unweighted (a complementary layer)."
  (and profile (cdr (assoc cluster-id (synthesis-profile-source-weights profile) :test #'string=))))

(defun outweighs-p (profile high-qid low-qid)
  (let ((high (profile-weight profile (qid-cluster-id high-qid)))
        (low (profile-weight profile (qid-cluster-id low-qid))))
    (and (realp high) (realp low) (> (- high low) +weight-inversion-margin+))))

(defun preferred-counterparts (wm profile qid)
  "QIDs aligned with QID (equivalent-role, partial-analog or subsumes) from a source that outweighs QID's."
  (sort (remove-duplicates
         (loop for alignment in (wm-alignments-of wm qid)
               for other = (if (string= qid (alignment-left-qid alignment))
                               (alignment-right-qid alignment)
                               (alignment-left-qid alignment))
               when (and (member (alignment-alignment-rel alignment) +promotion-alignment-rels+)
                         (outweighs-p profile other qid))
                 collect other)
         :test #'string=)
        #'string<))

(defun off-profile-p (wm derivation)
  (let ((profile (wm-active-profile wm)))
    (and profile (string/= (derivation-profile-id derivation) (synthesis-profile-id profile)))))

(defun stale-derivations-to-review (wm)
  "Borrows under an older profile whose source has an aligned counterpart in a now-heavier source.
→ JSON objects {derivation_id, lineage_id, operator, source_entities, preferred_counterparts}."
  (let ((profile (wm-active-profile wm)))
    (loop for derivation in (accounting-derivations wm)
          for preferred = (and (eq (derivation-operator derivation) :borrow)
                               (off-profile-p wm derivation)
                               (sort (remove-duplicates
                                      (loop for source in (derivation-source-qids derivation)
                                            append (preferred-counterparts wm profile source))
                                      :test #'string=)
                                     #'string<))
          when preferred
            collect (json-object "derivation_id" (derivation-id derivation)
                                 "lineage_id" (derivation-lineage-id derivation)
                                 "operator" (vocab-string (derivation-operator derivation))
                                 "source_entities" (coerce (derivation-source-qids derivation) 'vector)
                                 "preferred_counterparts" (coerce preferred 'vector)))))

(defun sources-from-cluster-p (wm qid cluster-id)
  "True when QID is an entity of CLUSTER-ID, or an own target a live derivation sources from CLUSTER-ID."
  (if (own-qid-p wm qid)
      (some (lambda (derivation)
              (some (lambda (source) (string= cluster-id (qid-cluster-id source)))
                    (derivation-source-qids derivation)))
            (deriving-derivations wm qid))
      (string= cluster-id (qid-cluster-id qid))))

(defun no-op-promotion-p (wm derivation source)
  "A subsumed SOURCE whose every by target already sources from SOURCE's own catalog is already
represented by the outweighing source; promoting it would change nothing."
  (and (eq (derivation-operator derivation) :subsumed)
       (derivation-by-qids derivation)
       (every (lambda (by) (sources-from-cluster-p wm by (qid-cluster-id source)))
              (derivation-by-qids derivation))))

(defun high-weight-candidates-to-promote (wm)
  "Sources set aside (subsumed, deferred, dropped) under an older profile that are aligned with an
entity of a source they now outweigh. A subsumed source whose by targets all derive from its own
catalog is not a candidate.
→ JSON objects {source_entity, current_operator, aligned_with, alignment_rel, derivation_id}."
  (let ((profile (wm-active-profile wm)))
    (loop for derivation in (accounting-derivations wm)
          when (and (member (derivation-operator derivation) +disposition-operators+) (off-profile-p wm derivation))
            append (loop for source in (derivation-source-qids derivation)
                         unless (no-op-promotion-p wm derivation source)
                         append (loop for alignment in (sort (copy-list (wm-alignments-of wm source)) #'string<
                                                             :key #'alignment-id)
                                      for other = (if (string= source (alignment-left-qid alignment))
                                                      (alignment-right-qid alignment)
                                                      (alignment-left-qid alignment))
                                      when (and (member (alignment-alignment-rel alignment) +promotion-alignment-rels+)
                                                (outweighs-p profile source other))
                                        collect (json-object "source_entity" source
                                                             "current_operator" (vocab-string (derivation-operator derivation))
                                                             "aligned_with" other
                                                             "alignment_rel" (vocab-string (alignment-alignment-rel alignment))
                                                             "derivation_id" (derivation-id derivation)))))))

(define-finding-rule stale-derivations (wm :pack :synthesis)
  "Derivations flagged for review by a reweight."
  (loop for derivation in (accounting-derivations wm)
        when (eq (derivation-status derivation) :stale-needs-review)
          collect (make-finding* :stale-derivation (wm-cluster-id wm) (copy-list (derivation-source-qids derivation))
                                 :detail (json-object "derivation_id" (derivation-id derivation)
                                                      "lineage_id" (derivation-lineage-id derivation)
                                                      "operator" (vocab-string (derivation-operator derivation))))))

(define-finding-rule re-derivation-prompts (wm :pack :synthesis)
  "Weight inversions and promotion candidates under the active profile; advisory work items."
  (append
   (mapcar (lambda (item)
             (make-finding* :re-derivation-prompt (wm-cluster-id wm)
                            (coerce (gethash "source_entities" item) 'list)
                            :severity :advisory
                            :detail (let ((detail (alexandria:copy-hash-table item)))
                                      (setf (gethash "prompt" detail) "demote")
                                      detail)))
           (stale-derivations-to-review wm))
   (mapcar (lambda (item)
             (make-finding* :re-derivation-prompt (wm-cluster-id wm) (list (gethash "source_entity" item))
                            :severity :advisory
                            :detail (let ((detail (alexandria:copy-hash-table item)))
                                      (setf (gethash "prompt" detail) "promote")
                                      detail)))
           (high-weight-candidates-to-promote wm))))

;;; Disposition targets

(defun dangling-disposition-targets (wm)
  "→ list of (derivation by-qid): own by targets of live subsumed derivations that no live derivation
creates any more."
  (loop for derivation in (accounting-derivations wm)
        when (eq (derivation-operator derivation) :subsumed)
          append (loop for by in (derivation-by-qids derivation)
                       when (and (own-qid-p wm by) (null (deriving-derivations wm by)))
                         collect (list derivation by))))

(define-finding-rule dangling-disposition-targets (wm :pack :synthesis)
  "A subsumed-by target whose deriving derivation was superseded; advisory, the gate does not wait on it."
  (loop for (derivation by) in (dangling-disposition-targets wm)
        collect (make-finding* :dangling-disposition-target (wm-cluster-id wm)
                               (append (copy-list (derivation-source-qids derivation)) (list by))
                               :severity :advisory
                               :detail (json-object "derivation_id" (derivation-id derivation)
                                                    "lineage_id" (derivation-lineage-id derivation)
                                                    "operator" (vocab-string (derivation-operator derivation))
                                                    "by" by))))
