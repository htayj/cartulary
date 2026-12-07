(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+pillar-meta-kinds+ +pillar-predicates+ +pillar-facets+ +relation-cardinalities+
            pillar-type-slug pillar-facets pillar-predicate-defs pillar-schema-cards
            ensure-pillar-definitions pillar-missing-facets source-catalog-cluster-p)))

;;; The four pillars of a Layer 1 source catalog (design §8.3.2). Each pillar is a built-in
;;; schema card (type slug = pillar name, meta-kind = pillar) whose entities must carry the
;;; pillar's facets. Required facets live in +PILLAR-FACETS+, not in the cards' expected
;;; predicates, so the baseline missing-expected-facet rule does not report them twice and
;;; alternatives (a root concept needs no supertype) are honoured.

(alexandria:define-constant +pillar-meta-kinds+ '(:concept :relation :invariant :operation) :test #'equal)

(alexandria:define-constant +pillar-predicates+
    '(("supertype" :single :entity :concept "The concept this one specializes.")
      ("root" :single :literal nil "True for a concept with no supertype.")
      ("identity-basis" :single :literal nil "What makes two instances the same instance.")
      ("lifetime-owner" :single :literal nil "What creates and destroys instances.")
      ("structural-relations" :multi :entity :concept "Concepts this one contains or references.")
      ("state-facets" :multi :literal nil "Mutable state an instance carries.")
      ("domain" :single :entity :concept "Concept a relation starts from.")
      ("range" :single :entity :concept "Concept a relation points to.")
      ("cardinality" :single :literal nil "One of 1:1, 1:N, N:1, M:N.")
      ("mutability" :single :literal nil "Whether and how the relation changes after creation.")
      ("inverse-slug" :single :literal nil "Slug of the inverse relation.")
      ("relation-kind" :single :literal nil
       "Ontological relation category: is-a, contains, part-of, owns, uses, mutates, constrains, derives-from, succeeds.")
      ("forward-verb" :single :literal nil
       "Active human-readable verb phrase from domain to range (e.g. belongs to, manages, uses).")
      ("inverse-verb" :single :literal nil
       "Active human-readable verb phrase from range to domain (e.g. contains, managed by, used by).")
      ("owned-by" :single :entity :concept "Concept that owns the lifetime of instances of this concept.")
      ("applies-to" :multi :entity :concept "Concepts an invariant constrains.")
      ("invariant-family" :single :literal nil "Controlled invariant family tag.")
      ("statement" :single :literal nil "The law, stated precisely.")
      ("typed-inputs" :multi :entity :concept "Concepts an operation takes.")
      ("mutates" :multi :entity :concept "Concepts an operation changes.")
      ("preserves-invariants" :multi :entity :invariant "Invariants an operation keeps.")
      ("failure-or-edge-cases" :multi :literal nil "How the operation fails or degrades.")
      ("anchored-in" :multi :literal nil "Source anchor key an entity was cataloged from."))
  :test #'equal
  :documentation "(slug cardinality value-kind inferred-target-meta-kind description). An entity-valued
facet's target meta-kind types the frontier stub it spawns. relation-kind, forward-verb, inverse-verb and
owned-by are optional: no pillar facet requires them.")

(alexandria:define-constant +pillar-facets+
    '((:concept ("supertype" "root") ("identity-basis") ("lifetime-owner") ("structural-relations")
       ("state-facets"))
      (:relation ("domain") ("range") ("cardinality") ("mutability") ("inverse-slug"))
      (:invariant ("applies-to") ("invariant-family") ("statement"))
      (:operation ("typed-inputs") ("mutates") ("preserves-invariants") ("failure-or-edge-cases")))
  :test #'equal
  :documentation "Pillar → required facets. Each facet is a list of predicates, any one of which satisfies it;
it is reported by its first predicate.")

(alexandria:define-constant +relation-cardinalities+ '("1:1" "1:N" "N:1" "M:N") :test #'equal)

(defun pillar-type-slug (meta-kind) (vocab-string meta-kind))

(defun pillar-facets (meta-kind)
  (rest (assoc meta-kind +pillar-facets+)))

(defun pillar-predicate (slug) (assoc slug +pillar-predicates+ :test #'string=))

(defun source-catalog-cluster-p (cluster) (typep cluster 'source-catalog-cluster))

(defun pillar-predicate-defs (cluster-id)
  (loop for (slug cardinality value-kind nil description) in +pillar-predicates+
        collect (make-instance 'predicate-def :cluster-id cluster-id :slug slug :cardinality cardinality
                                              :value-kind value-kind :description description)))

(defun pillar-schema-cards (cluster-id &optional (now (now-timestamp)))
  (loop for meta-kind in +pillar-meta-kinds+
        collect (make-instance 'schema-card :cluster-id cluster-id :type-slug (pillar-type-slug meta-kind)
                                            :meta-kind meta-kind :updated-at now)))

(defun missing-pillar-records (wm cluster-id)
  "Pillar cards and predicate definitions WM lacks. A user definition of a pillar slug is kept."
  (append (remove-if (lambda (card) (wm-schema-card wm (schema-card-type-slug card)))
                     (pillar-schema-cards cluster-id))
          (remove-if (lambda (definition) (wm-predicate-def wm (predicate-def-slug definition)))
                     (pillar-predicate-defs cluster-id))))

(defun add-pillar-definitions (changeset cluster-id &optional wm)
  (dolist (record (if wm
                      (missing-pillar-records wm cluster-id)
                      (append (pillar-schema-cards cluster-id) (pillar-predicate-defs cluster-id))))
    (changeset-upsert changeset record)))

(defun ensure-pillar-definitions (kb state &key agent-id)
  "Commit any missing pillar cards and predicate definitions. → the (possibly new) state."
  (let ((missing (missing-pillar-records (state-wm state) (state-cluster-id state))))
    (if (null missing)
        state
        (let ((changeset (make-changeset :cluster-id (state-cluster-id state)
                                         :expected-version (state-version state) :agent-id agent-id)))
          (dolist (record missing) (changeset-upsert changeset record))
          (commit-to-state kb state changeset)))))

;;; Facet presence

(defun facet-satisfied-p (wm qid alternatives)
  (or (some (lambda (predicate) (wm-facts-about wm qid predicate)) alternatives)
      (and (string= (first alternatives) "structural-relations")
           (some (lambda (info) (or (equal qid (relation-info-domain info)) (equal qid (relation-info-range info))))
                 (wm-relations wm)))))

(defun pillar-missing-facets (wm entity)
  "Required facets ENTITY's pillar lacks, by reporting predicate. A concept's structural relation may
also be a :relation entity with it as domain or range."
  (loop for alternatives in (pillar-facets (entity-meta-kind entity))
        unless (facet-satisfied-p wm (entity-qid entity) alternatives)
          collect (first alternatives)))
