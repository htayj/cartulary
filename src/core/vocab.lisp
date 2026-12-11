(in-package #:cartulary.core)

(alexandria:define-constant +contract-version+ "1.2.0"
  :test #'string=
  :documentation "Version of the frozen ACTION_PLAN §2 contract. Bump on any contract change.")

(alexandria:define-constant +embedding-dimension+ 384
  :test #'=
  :documentation "Dimension of entity embedding vectors.")

(defvar *vocabularies* (make-hash-table :test 'eq)
  "Closed vocabulary name → list of member keywords.")

(defmacro define-vocabulary (name constant &body members)
  `(progn
     (alexandria:define-constant ,constant ',members :test #'equal)
     (deftype ,name () '(member ,@members))
     (setf (gethash ',name *vocabularies*) ,constant)
     ',name))

(define-vocabulary layer-kind +layer-kinds+
  :general :source-catalog :synthesis :app-design)

(define-vocabulary meta-kind +meta-kinds+
  :concept :relation :invariant :operation :lifecycle-state :scenario :component :general)

(define-vocabulary fact-status +fact-statuses+
  :active :retracted :disputed :human-verified :blocked)

(alexandria:define-constant +live-fact-statuses+ '(:active :disputed :human-verified)
  :test #'equal
  :documentation "Fact statuses whose facts are currently believed.")

(define-vocabulary derivation-operator +derivation-operators+
  :borrow :adapt :split :merge :rename :bridge-new :subsumed :defer :drop)

(define-vocabulary alignment-rel +alignment-rels+
  :equivalent-role :partial-analog :subsumes :complementary-layer :false-friend)

(define-vocabulary invariant-family +invariant-families+
  :cardinality-sharing :exclusivity :topology :geometry-authority
  :focus-vs-control :lifetime-decoupling :dispatch-order)

(define-vocabulary finding-kind +finding-kinds+
  :missing-expected-facet :frontier-stub :single-valued-contradiction :absence-contradiction :possible-duplicate
  :uncataloged-anchor :four-pillar-gap :missing-behavioral-facets :unanswered-cq
  :unaligned-homonym :unaccounted-source-entity :invariant-conflict
  :re-derivation-prompt :stale-derivation
  :blocked-by-unverified-synthesis :untraced-design-entity
  :dangling-disposition-target
  :missing-summary :overly-specific-predicate :isolated-entity :flat-taxonomy
  :dangling-inverse-predicate :non-bijective-inverse-predicate
  :polymorphic-literal-predicate :undeclared-predicate)

(define-vocabulary gate-status +gate-statuses+
  :draft :ready :stale-under-reweight :blocked)

(define-vocabulary anchor-kind +anchor-kinds+
  :manual-section :package-symbol :cli-schema :source-file)

(define-vocabulary cardinality +cardinalities+
  :single :multi)

(define-vocabulary value-kind +value-kinds+
  :entity :literal)

(define-vocabulary support-type +support-types+
  :source :human :rule :derivation)

(define-vocabulary rule-direction +rule-directions+
  :backward :forward)

(define-vocabulary coverage-status +coverage-statuses+
  :uncataloged :cataloged :out-of-scope)

(define-vocabulary cq-status +cq-statuses+
  :unanswered :answered :not-supported-in-source)

(define-vocabulary derivation-status +derivation-statuses+
  :active :stale-needs-review :superseded)

(define-vocabulary severity +severities+
  :blocking :advisory)

(define-vocabulary drop-reason +drop-reasons+
  :wrong-paradigm :superseded :host-delegated :out-of-product-scope)

(define-vocabulary literal-datatype +literal-datatypes+
  :string :integer :decimal :boolean :date :json)

(define-vocabulary on-conflict-policy +on-conflict-policies+
  :dispute :reject)

(define-vocabulary on-references-policy +on-references-policies+
  :reject :retract)

(define-vocabulary import-format +import-formats+
  :jsonl :joshua-derivations :statice-dump :lisp)

(define-vocabulary tool-mode +tool-modes+
  :general :catalog :synthesize :design)

(define-vocabulary export-format +export-formats+
  :jsonl :trig :statice :joshua :lisp)

(define-vocabulary export-scope +export-scopes+
  :full :schema)

(define-vocabulary export-status +export-statuses+
  :all :active)

(define-vocabulary export-encoding +export-encodings+
  :utf8 :ascii-lossy :ascii-json-escape)

(define-vocabulary export-anchor-mode +export-anchor-modes+
  :inline :batches :omit)

(define-vocabulary export-justifications-mode +export-justifications-modes+
  :true :false :auto)

(define-vocabulary statice-profile +statice-profiles+
  :reified-466 :domain-466)

(define-vocabulary joshua-mode +joshua-modes+
  :per-predicate :typed-generic)

(define-vocabulary joshua-tms +joshua-tms-models+
  :ltms :default)

(define-vocabulary import-if-exists +import-if-exists-policies+
  :error :replace)

(define-vocabulary match-kind +match-kinds+
  :exact :alias :trigram :embedding)

(define-vocabulary event-kind +event-kinds+
  :cluster-created :tell :untell :entity-defined :anchors-seeded :anchor-scoped
  :cq-resolved :gate-changed :alignment-recorded :derivation-applied :profile-reweighted)

(defun vocabulary-members (name)
  (multiple-value-bind (members found) (gethash name *vocabularies*)
    (unless found
      (error "Unknown closed vocabulary ~S." name))
    members))

(defun vocab-string (keyword)
  "Wire spelling of a closed-vocabulary keyword: its lowercase name."
  (string-downcase (symbol-name keyword)))

(defun vocabulary-strings (name)
  (mapcar #'vocab-string (vocabulary-members name)))

(defun vocab-member-p (name value)
  (and (keywordp value) (member value (vocabulary-members name)) t))

(defun parse-vocab (name string &key (field (kebab->snake name)))
  "Map wire STRING to its keyword in vocabulary NAME without interning anything."
  (or (and (stringp string)
           (find string (vocabulary-members name) :key #'vocab-string :test #'string=))
      (invalid field "~S is not one of ~{~A~^, ~}." string (vocabulary-strings name))))

(defun check-vocab (name value &key (field (kebab->snake name)))
  "Return VALUE when it is a member keyword of vocabulary NAME; signal VALIDATION-ERROR otherwise."
  (if (vocab-member-p name value)
      value
      (invalid field "~S is not one of ~{~A~^, ~}." value (vocabulary-strings name))))
