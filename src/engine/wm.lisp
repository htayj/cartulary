(in-package #:cartulary.engine)

;;; Working memory: hash indexes over one cluster snapshot (plus imported snapshots for
;;; Layer 2), built in a single pass. Rules are plain CL functions over these indexes
;;; (spikes/lisa.md: LISA's unindexed joins were ~1,000× slower). Indexes that only some
;;; rule packs need are derived lazily through WM-MEMO, so a cold build stays O(N).

(alexandria:define-constant +live-fact-statuses+ '(:active :disputed :human-verified)
  :test #'equal
  :documentation "Fact statuses whose facts are currently believed.")

(defun live-fact-p (fact)
  (and (member (fact-status fact) +live-fact-statuses+) t))

(defstruct (wm-index (:constructor %make-wm-index) (:copier nil) (:conc-name wm-))
  (snapshot nil)
  (cluster nil)
  (cluster-id "" :type string)
  (qid-prefix "" :type string)
  (imports (make-hash-table :test 'equal))
  (entities (make-hash-table :test 'equal))
  (entities-by-type (make-hash-table :test 'equal))
  (stubs '() :type list)
  (facts (make-hash-table :test 'equal))
  (live-facts '() :type list)
  (non-live-facts '() :type list)
  (facts-by-subject-predicate (make-hash-table :test 'equal))
  (facts-by-subject (make-hash-table :test 'equal))
  (facts-by-object (make-hash-table :test 'equal))
  (facts-by-predicate (make-hash-table :test 'equal))
  (predicate-defs (make-hash-table :test 'equal))
  (inverse-predicates (make-hash-table :test 'equal))
  (schema-cards (make-hash-table :test 'equal))
  (justifications-by-fact (make-hash-table :test 'equal))
  (justifications-by-id (make-hash-table :test 'equal))
  (anchors-by-key (make-hash-table :test 'equal))
  (anchors-by-id (make-hash-table :test 'equal))
  (cq-resolutions (make-hash-table :test 'equal))
  (alignments '() :type list)
  (alignments-by-entity (make-hash-table :test 'equal))
  (alignments-by-pair (make-hash-table :test 'equal))
  (profiles '() :type list)
  (derivations (make-hash-table :test 'equal))
  (active-derivations '() :type list)
  (derivations-by-source (make-hash-table :test 'equal))
  (derivations-by-lineage (make-hash-table :test 'equal))
  (rules (make-hash-table :test 'equal))
  (backward-rules-by-predicate (make-hash-table :test 'equal))
  (forward-rules '() :type list)
  (derived-fact-ids (make-hash-table :test 'equal))
  (derived (make-hash-table :test 'equal)))

(defgeneric wm-of (state)
  (:documentation "The WM-INDEX rules read for STATE. The engine's cluster-state specializes this.")
  (:method ((state wm-index)) state))

(defun wm-memo (wm key thunk)
  "Cache THUNK's value in WM under KEY: the hook for lazily derived indexes."
  (multiple-value-bind (value found) (gethash key (wm-derived wm))
    (if found
        value
        (setf (gethash key (wm-derived wm)) (funcall thunk)))))

(defun pair-key (a b)
  (if (string< a b) (format nil "~A~C~A" a #\Newline b) (format nil "~A~C~A" b #\Newline a)))

(defun object-ref-key (object)
  "Canonical equality key for an object ref, disjoint across entity, literal, and absent."
  (cond ((entity-object-p object) (concatenate 'string "E:" (object-qid object)))
        ((absent-object-p object) "A")
        (t (with-output-to-string (out)
             (write-string "L:" out)
             (cartulary.core::write-object-ref-json object out)))))

(defun fact-object-key (fact)
  "Equality key for a fact's object."
  (object-ref-key (fact-object fact)))

(defun rule-sort-before-p (a b)
  (or (> (rule-importance a) (rule-importance b))
      (and (= (rule-importance a) (rule-importance b))
           (string< (rule-name a) (rule-name b)))))

(defun extract-head-predicates (head)
  "Extract concrete predicate slugs (or :wildcard) from a rule HEAD JSON/plist pattern or sequence."
  (let ((patterns (cond ((hash-table-p head) (list head))
                        ((and (vectorp head) (not (stringp head))) (coerce head 'list))
                        ((and (consp head) (keywordp (first head))) (list head))
                        ((consp head) head)
                        (t nil)))
        (preds '()))
    (dolist (pat patterns (remove-duplicates (nreverse preds) :test #'equal))
      (let ((p (cond ((hash-table-p pat) (gethash "predicate" pat))
                     ((listp pat) (getf pat :predicate))
                     (t nil))))
        (cond ((and (stringp p) (plusp (length p)) (not (char= (char p 0) #\?)) (not (string= p "_")))
               (push p preds))
              (t (push :wildcard preds)))))))

(defun wm-index-live-fact (wm fact &key derived)
  "Insert live FACT into WM's fact indexes (used for materialized forward-rule facts)."
  (setf (gethash (fact-id fact) (wm-facts wm)) fact)
  (when derived
    (setf (gethash (fact-id fact) (wm-derived-fact-ids wm)) t))
  (push fact (wm-live-facts wm))
  (push fact (gethash (cons (fact-subject fact) (fact-predicate fact))
                      (wm-facts-by-subject-predicate wm)))
  (push fact (gethash (fact-subject fact) (wm-facts-by-subject wm)))
  (push fact (gethash (fact-predicate fact) (wm-facts-by-predicate wm)))
  (alexandria:when-let ((qid (object-qid (fact-object fact))))
    (push fact (gethash qid (wm-facts-by-object wm))))
  fact)

(defun wm-index-justification (wm justification)
  (setf (gethash (justification-id justification) (wm-justifications-by-id wm)) justification)
  (push justification (gethash (justification-fact-id justification) (wm-justifications-by-fact wm)))
  justification)

(defun wm-rule (wm name)
  (gethash name (wm-rules wm)))

(defun wm-backward-rules-for (wm predicate)
  "Enabled :backward rules matching PREDICATE (including wildcard-head rules), ordered by importance."
  (let ((specific (gethash predicate (wm-backward-rules-by-predicate wm)))
        (wild (gethash :wildcard (wm-backward-rules-by-predicate wm))))
    (cond ((null wild) specific)
          ((null specific) wild)
          (t (stable-sort (remove-duplicates (append specific wild) :test #'eq) #'rule-sort-before-p)))))

(defun wm-derived-fact-p (wm fact-id)
  (and (gethash fact-id (wm-derived-fact-ids wm)) t))

(defun wm-persisted-fact-p (wm fact-id)
  (and (wm-fact wm fact-id) (not (wm-derived-fact-p wm fact-id))))

(defun build-wm-index (snapshot &key imports)
  "Index SNAPSHOT in one pass. IMPORTS: snapshots of imported clusters, indexed alongside."
  (let* ((cluster (snapshot-cluster snapshot))
         (cluster-id (cluster-id cluster))
         (entity-count (max 16 (length (snapshot-entities snapshot))))
         (fact-count (max 16 (length (snapshot-facts snapshot))))
         (wm (flet ((table (size) (make-hash-table :test 'equal :size size)))
               (%make-wm-index :snapshot snapshot :cluster cluster :cluster-id cluster-id
                               :qid-prefix (format nil "~A#" cluster-id)
                               :entities (table entity-count)
                               :facts (table fact-count)
                               :facts-by-subject-predicate (table fact-count)
                               :facts-by-subject (table entity-count)
                               :facts-by-object (table entity-count)))))
    (dolist (imported imports)
      (setf (gethash (snapshot-cluster-id imported) (wm-imports wm)) (build-wm-index imported)))
    (dolist (entity (snapshot-entities snapshot))
      (setf (gethash (entity-qid entity) (wm-entities wm)) entity)
      (alexandria:when-let ((type (entity-type-slug entity)))
        (push entity (gethash type (wm-entities-by-type wm))))
      (when (entity-stub-p entity)
        (push entity (wm-stubs wm))))
    (dolist (fact (snapshot-facts snapshot))
      (setf (gethash (fact-id fact) (wm-facts wm)) fact)
      (if (live-fact-p fact)
          (progn
            (push fact (wm-live-facts wm))
            (push fact (gethash (cons (fact-subject fact) (fact-predicate fact))
                                (wm-facts-by-subject-predicate wm)))
            (push fact (gethash (fact-subject fact) (wm-facts-by-subject wm)))
            (push fact (gethash (fact-predicate fact) (wm-facts-by-predicate wm)))
            (alexandria:when-let ((qid (object-qid (fact-object fact))))
              (push fact (gethash qid (wm-facts-by-object wm)))))
          (push fact (wm-non-live-facts wm))))
    (dolist (justification (snapshot-justifications snapshot))
      (setf (gethash (justification-id justification) (wm-justifications-by-id wm)) justification)
      (push justification (gethash (justification-fact-id justification) (wm-justifications-by-fact wm))))
    (dolist (definition (snapshot-predicate-defs snapshot))
      (let ((slug (predicate-def-slug definition))
            (inverse (predicate-def-inverse-slug definition)))
        (setf (gethash slug (wm-predicate-defs wm)) definition)
        (when inverse
          (pushnew inverse (gethash slug (wm-inverse-predicates wm)) :test #'string=)
          (pushnew slug (gethash inverse (wm-inverse-predicates wm)) :test #'string=))))
    (maphash (lambda (slug inverses)
               (setf (gethash slug (wm-inverse-predicates wm))
                     (sort inverses #'string<)))
             (wm-inverse-predicates wm))
    (dolist (card (snapshot-schema-cards snapshot))
      (setf (gethash (schema-card-type-slug card) (wm-schema-cards wm)) card))
    (dolist (anchor (snapshot-anchors snapshot))
      (setf (gethash (source-anchor-anchor-key anchor) (wm-anchors-by-key wm)) anchor
            (gethash (source-anchor-id anchor) (wm-anchors-by-id wm)) anchor))
    (dolist (resolution (snapshot-cq-resolutions snapshot))
      (setf (gethash (cq-resolution-cq-code resolution) (wm-cq-resolutions wm)) resolution))
    (dolist (alignment (snapshot-alignments snapshot))
      (push alignment (wm-alignments wm))
      (push alignment (gethash (alignment-left-qid alignment) (wm-alignments-by-entity wm)))
      (push alignment (gethash (alignment-right-qid alignment) (wm-alignments-by-entity wm)))
      (push alignment (gethash (pair-key (alignment-left-qid alignment) (alignment-right-qid alignment))
                               (wm-alignments-by-pair wm))))
    (setf (wm-profiles wm) (copy-list (snapshot-profiles snapshot)))
    (dolist (derivation (snapshot-derivations snapshot))
      (setf (gethash (derivation-id derivation) (wm-derivations wm)) derivation)
      (push derivation (gethash (derivation-lineage-id derivation) (wm-derivations-by-lineage wm)))
      (when (eq (derivation-status derivation) :active)
        (push derivation (wm-active-derivations wm))
        (dolist (source (derivation-source-qids derivation))
          (push derivation (gethash source (wm-derivations-by-source wm))))))
    (when (snapshot-rules snapshot)
      (let ((forward '()))
        (dolist (rule (snapshot-rules snapshot))
          (setf (gethash (rule-name rule) (wm-rules wm)) rule)
          (when (rule-enabled-p rule)
            (ecase (rule-direction rule)
              (:forward (push rule forward))
              (:backward
               (dolist (pred (extract-head-predicates (rule-head rule)))
                 (push rule (gethash pred (wm-backward-rules-by-predicate wm))))))))
        (when forward
          (setf (wm-forward-rules wm) (stable-sort forward #'rule-sort-before-p)))
        (maphash (lambda (pred rules)
                   (setf (gethash pred (wm-backward-rules-by-predicate wm))
                         (stable-sort rules #'rule-sort-before-p)))
                 (wm-backward-rules-by-predicate wm))))
    wm))

;;; Entity & fact queries

(defun own-qid-p (wm qid)
  (let ((prefix (wm-qid-prefix wm)))
    (and (> (length qid) (length prefix))
         (string= prefix qid :end2 (length prefix)))))

(defun wm-entity (wm qid)
  "The entity QID in WM's own cluster or in an imported one, or NIL."
  (or (gethash qid (wm-entities wm))
      (let ((hash (position #\# qid)))
        (and hash
             (alexandria:when-let ((imported (gethash (subseq qid 0 hash) (wm-imports wm))))
               (gethash qid (wm-entities imported)))))))

(defun wm-imported (wm cluster-id)
  (gethash cluster-id (wm-imports wm)))

(defun wm-imported-indexes (wm)
  (sort (alexandria:hash-table-values (wm-imports wm)) #'string< :key #'wm-cluster-id))

(defun wm-fact (wm fact-id)
  (gethash fact-id (wm-facts wm)))

(defun wm-justification (wm justification-id)
  (gethash justification-id (wm-justifications-by-id wm)))

(defun wm-facts-about (wm subject &optional predicate)
  "Live facts with SUBJECT (and PREDICATE)."
  (if predicate
      (gethash (cons subject predicate) (wm-facts-by-subject-predicate wm))
      (gethash subject (wm-facts-by-subject wm))))

(defun wm-facts-referencing (wm qid)
  "Live facts whose object is the entity QID."
  (gethash qid (wm-facts-by-object wm)))

(defun wm-facts-with-predicate (wm predicate)
  (gethash predicate (wm-facts-by-predicate wm)))

(defun wm-predicate-def (wm slug)
  (gethash slug (wm-predicate-defs wm)))

(defun wm-predicate-inverses (wm slug)
  "Sorted list of predicate slugs declared as inverses of SLUG (bidirectionally)."
  (gethash slug (wm-inverse-predicates wm)))

(defun wm-single-valued-p (wm predicate)
  (let ((definition (wm-predicate-def wm predicate)))
    (and definition (eq (predicate-def-cardinality definition) :single))))

(defun wm-subject-predicates (wm subject)
  "Distinct predicates of SUBJECT's live facts."
  (remove-duplicates (mapcar #'fact-predicate (wm-facts-about wm subject)) :test #'string=))

(defun wm-entities-with-term (wm term)
  "Own non-tombstoned entities whose slug, canonical name or an alias normalizes to NORMALIZE-TERM of TERM."
  (gethash (normalize-term term)
           (wm-memo wm :term-index
                    (lambda ()
                      (let ((index (make-hash-table :test 'equal)))
                        (loop for entity being the hash-values of (wm-entities wm)
                              unless (entity-tombstoned-p entity)
                                do (dolist (text (list* (entity-slug entity) (entity-canonical-name entity)
                                                        (entity-aliases entity)))
                                     (when text
                                       (pushnew entity (gethash (normalize-term text) index)))))
                        index)))))

;;; Types & schema cards

(defun wm-schema-card (wm type)
  (gethash type (wm-schema-cards wm)))

(defun wm-type-ancestors (wm type)
  "TYPE followed by its schema-card ancestors, nearest first (BFS); traverses both parent_type and parent_types; parent cycles are cut."
  (let ((cache (wm-memo wm :type-ancestors (lambda () (make-hash-table :test 'equal)))))
    (multiple-value-bind (value found) (gethash type cache)
      (if found
          value
          (setf (gethash type cache)
                (let ((seen (make-hash-table :test 'equal))
                      (queue (list type))
                      (result '()))
                  (setf (gethash type seen) t)
                  (loop while queue
                        for current = (pop queue)
                        do (push current result)
                           (alexandria:when-let ((card (wm-schema-card wm current)))
                             (dolist (parent (schema-card-parents card))
                               (unless (gethash parent seen)
                                 (setf (gethash parent seen) t)
                                 (setf queue (nconc queue (list parent)))))))
                  (nreverse result)))))))

(defun wm-expected-predicates (wm type)
  "Expected predicates of TYPE including every inherited schema card, sorted."
  (let ((cache (wm-memo wm :expected-closure (lambda () (make-hash-table :test 'equal)))))
    (multiple-value-bind (value found) (gethash type cache)
      (if found
          value
          (setf (gethash type cache)
                (sort (remove-duplicates
                       (loop for ancestor in (wm-type-ancestors wm type)
                             for card = (wm-schema-card wm ancestor)
                             when card append (schema-card-expected-predicates card))
                       :test #'string=)
                      #'string<))))))

(defun wm-type-descendants (wm type)
  "TYPE and every type whose schema-card chain reaches it, sorted; traverses both parent_type and parent_types."
  (let ((children (wm-memo wm :type-children
                           (lambda ()
                             (let ((index (make-hash-table :test 'equal)))
                               (loop for card being the hash-values of (wm-schema-cards wm)
                                     do (dolist (parent (schema-card-parents card))
                                          (pushnew (schema-card-type-slug card) (gethash parent index)
                                                   :test #'string=)))
                               index)))))
    (let ((seen '()))
      (labels ((walk (current)
                 (unless (member current seen :test #'string=)
                   (push current seen)
                   (mapc #'walk (gethash current children)))))
        (walk type))
      (sort seen #'string<))))

(defun wm-entities-of-type (wm type &key (include-subtypes t) include-tombstoned)
  (sort (loop for each in (if include-subtypes (wm-type-descendants wm type) (list type))
              append (loop for entity in (gethash each (wm-entities-by-type wm))
                           when (or include-tombstoned (not (entity-tombstoned-p entity)))
                             collect entity))
        #'string< :key #'entity-qid))

;;; Layer 1 / Layer 2 accessors

(defun wm-anchor (wm anchor-key) (gethash anchor-key (wm-anchors-by-key wm)))
(defun wm-anchor-by-id (wm anchor-id) (gethash anchor-id (wm-anchors-by-id wm)))

(defun wm-anchors-with-status (wm status)
  (sort (loop for anchor being the hash-values of (wm-anchors-by-key wm)
              when (eq (source-anchor-coverage-status anchor) status) collect anchor)
        #'string< :key #'source-anchor-anchor-key))

(defun wm-cq-resolution (wm cq-code) (gethash cq-code (wm-cq-resolutions wm)))

(defun wm-alignments-of (wm qid) (gethash qid (wm-alignments-by-entity wm)))

(defun wm-alignments-between (wm a b)
  (gethash (pair-key a b) (wm-alignments-by-pair wm)))

(defun wm-active-profile (wm)
  "The active synthesis profile; the latest by creation time when several are active."
  (first (sort (remove-if-not #'synthesis-profile-active-p (copy-list (wm-profiles wm)))
               #'string> :key (lambda (profile) (or (synthesis-profile-created-at profile) "")))))

(defun wm-derivation (wm derivation-id) (gethash derivation-id (wm-derivations wm)))

(defun wm-derivations-of-source (wm qid)
  "Active derivations listing QID among their source entities."
  (gethash qid (wm-derivations-by-source wm)))

(defun wm-lineage (wm lineage-id) (gethash lineage-id (wm-derivations-by-lineage wm)))

;;; Effective invariants & relations (Layer-1 base; Layer-2 propagation extends via WM-MEMO)

(defstruct (invariant-info (:copier nil))
  (qid "" :type string)
  (family nil)
  (applies-to '() :type list)
  (statement nil))

(defstruct (relation-info (:copier nil))
  (qid "" :type string)
  (domain nil)
  (range nil)
  (cardinality nil)
  (mutability nil)
  (inverse nil))

(defun fact-value (fact)
  "The object of FACT as a QID or a literal value (NIL for absent)."
  (let ((object (fact-object fact)))
    (cond ((entity-object-p object) (object-qid object))
          ((literal-object-p object) (object-literal-value object))
          (t nil))))

(defun wm-first-value (wm subject predicate)
  "Value of the smallest-id live positive fact SUBJECT PREDICATE ?, or NIL."
  (alexandria:when-let ((facts (remove-if (lambda (fact) (absent-object-p (fact-object fact)))
                                          (wm-facts-about wm subject predicate))))
    (fact-value (first (sort (copy-list facts) #'string< :key #'fact-id)))))

(defun wm-values (wm subject predicate)
  (sort (remove-duplicates
         (loop for fact in (wm-facts-about wm subject predicate)
               unless (absent-object-p (fact-object fact))
                 collect (fact-value fact))
         :test #'equal)
        #'string< :key #'princ-to-string))

(defun vocab-or-nil (vocabulary value)
  (and (stringp value) (find value (vocabulary-members vocabulary) :key #'vocab-string :test #'string=)))

(defun wm-entities-of-meta-kind (wm meta-kind &key include-tombstoned)
  (sort (loop for entity being the hash-values of (wm-entities wm)
              when (and (eq (entity-meta-kind entity) meta-kind)
                        (not (entity-stub-p entity))
                        (or include-tombstoned (not (entity-tombstoned-p entity))))
                collect entity)
        #'string< :key #'entity-qid))

(defun wm-invariants (wm)
  "INVARIANT-INFO for every defined :invariant entity, from its applies-to, invariant-family and statement facts."
  (wm-memo wm :invariants
           (lambda ()
             (mapcar (lambda (entity)
                       (let ((qid (entity-qid entity)))
                         (make-invariant-info
                          :qid qid
                          :family (vocab-or-nil 'invariant-family (wm-first-value wm qid "invariant-family"))
                          :applies-to (remove-if-not #'stringp (wm-values wm qid "applies-to"))
                          :statement (wm-first-value wm qid "statement"))))
                     (wm-entities-of-meta-kind wm :invariant)))))

(defun wm-invariants-for (wm qid)
  "Invariants whose applies-to includes QID."
  (gethash qid (wm-memo wm :invariants-by-entity
                        (lambda ()
                          (let ((index (make-hash-table :test 'equal)))
                            (dolist (info (wm-invariants wm) index)
                              (dolist (target (invariant-info-applies-to info))
                                (push info (gethash target index)))))))))

(defun wm-relations (wm)
  "RELATION-INFO for every defined :relation entity."
  (wm-memo wm :relations
           (lambda ()
             (mapcar (lambda (entity)
                       (let ((qid (entity-qid entity)))
                         (make-relation-info :qid qid
                                             :domain (wm-first-value wm qid "domain")
                                             :range (wm-first-value wm qid "range")
                                             :cardinality (wm-first-value wm qid "cardinality")
                                             :mutability (wm-first-value wm qid "mutability")
                                             :inverse (wm-first-value wm qid "inverse-slug"))))
                     (wm-entities-of-meta-kind wm :relation)))))

(defun wm-relations-from (wm qid)
  "Relations whose domain is QID."
  (gethash qid (wm-memo wm :relations-by-domain
                        (lambda ()
                          (let ((index (make-hash-table :test 'equal)))
                            (dolist (info (wm-relations wm) index)
                              (when (stringp (relation-info-domain info))
                                (push info (gethash (relation-info-domain info) index)))))))))

;;; Rule registry: rules are functions WM → list of FINDING, grouped by rule pack.

(defvar *rule-packs* (make-hash-table :test 'eq)
  "Rule pack keyword → list of (rule-name . function), in definition order.")

(defmacro define-finding-rule (name (wm &key (pack :baseline)) &body body)
  "Define rule NAME in PACK. BODY reads WM and returns a list of FINDINGs."
  (let ((function-name (alexandria:symbolicate '#:rule/ name)))
    `(progn
       (defun ,function-name (,wm) ,@body)
       (register-rule ,pack ',name ',function-name)
       ',name)))

(defun register-rule (pack name function-name)
  (let* ((rules (gethash pack *rule-packs*))
         (existing (assoc name rules)))
    (if existing
        (setf (cdr existing) function-name)
        (setf (gethash pack *rule-packs*) (append rules (list (cons name function-name)))))
    name))

(defun pack-rules (pack)
  (mapcar #'car (gethash pack *rule-packs*)))

(defun run-rule-packs (packs wm)
  "Every finding from the rules of PACKS over WM, unsorted."
  (loop for pack in (remove-duplicates packs :from-end t)
        append (loop for (nil . function-name) in (gethash pack *rule-packs*)
                     append (funcall function-name wm))))
