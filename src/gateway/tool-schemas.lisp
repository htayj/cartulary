(in-package #:cartulary.gateway)

;;; The 22 agent tools (ACTION_PLAN §2.4, plus suggest_merge in contract 1.1.0) as JSON Schema 2020-12, plus mode visibility.
;;; Schemas are jzon-shaped values (see CARTULARY.CORE:JSON-OBJECT); NIL means JSON false.
;;; Every object schema with "properties" sets additionalProperties:false; map-shaped
;;; objects constrain propertyNames and additionalProperties instead.

(alexandria:define-constant +json-schema-dialect+
    "https://json-schema.org/draft/2020-12/schema" :test #'string=)

;;; Schema constructors

(defun s-string (&key pattern min-length format)
  (let ((schema (json-object "type" "string")))
    (when pattern (setf (gethash "pattern" schema) pattern))
    (when min-length (setf (gethash "minLength" schema) min-length))
    (when format (setf (gethash "format" schema) format))
    schema))

(defun s-numeric (type minimum maximum default default-p)
  (let ((schema (json-object "type" type)))
    (when minimum (setf (gethash "minimum" schema) minimum))
    (when maximum (setf (gethash "maximum" schema) maximum))
    (when default-p (setf (gethash "default" schema) default))
    schema))

(defun s-integer (&key minimum maximum (default nil default-p))
  (s-numeric "integer" minimum maximum default default-p))

(defun s-number (&key minimum maximum (default nil default-p))
  (s-numeric "number" minimum maximum default default-p))

(defun s-count () (s-integer :minimum 0))

(defun s-boolean (&key (default nil default-p))
  (let ((schema (json-object "type" "boolean")))
    (when default-p (setf (gethash "default" schema) default))
    schema))

(defun s-array (items &key min-items max-items)
  (let ((schema (json-object "type" "array" "items" items)))
    (when min-items (setf (gethash "minItems" schema) min-items))
    (when max-items (setf (gethash "maxItems" schema) max-items))
    schema))

(defun s-pair (first second)
  (json-object "type" "array" "prefixItems" (vector first second)
               "items" nil "minItems" 2 "maxItems" 2))

(defun s-any () (json-object))

(defun s-nullable (schema)
  (json-object "anyOf" (vector schema (json-object "type" "null"))))

(defun s-enum (strings &key (default nil default-p))
  (let ((schema (json-object "type" "string" "enum" (coerce strings 'vector))))
    (when default-p (setf (gethash "default" schema) default))
    schema))

(defun s-vocab (vocabulary &key only (default nil default-p))
  (let ((strings (if only (mapcar #'vocab-string only) (vocabulary-strings vocabulary))))
    (if default-p (s-enum strings :default default) (s-enum strings))))

(defun req (name schema) (list name schema t))
(defun opt (name schema) (list name schema nil))

(defun s-object (&rest properties)
  (let ((props (json-object))
        (required '()))
    (loop for (name schema required-p) in properties
          do (setf (gethash name props) schema)
             (when required-p (push name required)))
    (let ((schema (json-object "type" "object" "properties" props "additionalProperties" nil)))
      (when required
        (setf (gethash "required" schema) (coerce (nreverse required) 'vector)))
      schema)))

(defun s-map (value-schema &key key-schema)
  (let ((schema (json-object "type" "object" "additionalProperties" value-schema)))
    (when key-schema (setf (gethash "propertyNames" schema) key-schema))
    schema))

(defun s-free-object ()
  (json-object "type" "object" "additionalProperties" t))

(defun with-keys (schema &rest keys-and-values)
  (let ((copy (alexandria:copy-hash-table schema)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key copy) value))
    copy))

;;; Shared types

(defun s-cluster-id () (s-string :pattern +cluster-id-pattern+))
(defun s-slug () (s-string :pattern +slug-pattern+))
(defun s-qid () (s-string :pattern +qid-pattern+))
(defun s-ref () (s-string :pattern +ref-pattern+))
(defun s-uuid () (s-string :pattern +uuid-pattern+))
(defun s-timestamp () (s-string :format "date-time"))
(defun s-text () (s-string :min-length 1))
(defun s-nullable-string () (s-nullable (s-string)))
(defun s-unit-interval (&rest default) (apply #'s-number :minimum 0 :maximum 1 (when default (list :default (first default)))))

(defun s-object-ref (entity-schema)
  (json-object "oneOf"
               (vector (s-object (req "entity" entity-schema))
                       (s-object (req "literal" (s-any))
                                 (opt "datatype" (s-vocab 'literal-datatype)))
                       (s-object (req "absent" (json-object "const" t))))))

(defun s-assertion ()
  (s-object (req "subject" (s-ref))
            (req "predicate" (s-slug))
            (req "object" (s-object-ref (s-ref)))))

(defun s-entity-spec ()
  (s-object (req "slug" (s-slug))
            (req "canonical_name" (s-text))
            (opt "aliases" (s-array (s-text)))
            (opt "type" (s-slug))
            (opt "summary" (s-string))
            (opt "force_new" (s-boolean :default nil))))

(defun s-mutate-entity-spec ()
  (s-object (req "slug" (s-slug))
            (opt "canonical_name" (s-text))
            (opt "aliases" (s-array (s-text)))
            (opt "type" (s-slug))
            (opt "summary" (s-string))
            (opt "force_new" (s-boolean :default nil))))

(defun s-untell-spec ()
  (s-object (req "fact_id" (s-uuid))
            (req "reason" (s-text))))

(defun s-weights ()
  (s-map (s-nullable (s-unit-interval)) :key-schema (s-cluster-id)))

(defun s-cluster-info ()
  (s-object (req "id" (s-cluster-id))
            (req "layer_kind" (s-vocab 'layer-kind))
            (req "description" (s-nullable-string))
            (req "prefix" (s-nullable-string))
            (req "gate_status" (s-vocab 'gate-status))
            (req "version" (s-count))
            (req "parent_revision" (s-nullable (s-cluster-id)))
            (req "imports" (s-array (s-cluster-id)))
            (req "last_commit" (s-nullable (s-uuid)))
            (req "created_at" (s-nullable (s-timestamp)))))

(defun entity-properties ()
  (list (req "qid" (s-qid))
        (req "cluster" (s-cluster-id))
        (req "slug" (s-slug))
        (req "canonical_name" (s-nullable-string))
        (req "aliases" (s-array (s-string)))
        (req "summary" (s-nullable-string))
        (req "type" (s-nullable (s-slug)))
        (req "meta_kind" (s-vocab 'meta-kind))
        (req "is_stub" (s-boolean))
        (opt "tombstoned" (s-boolean))
        (req "created_by" (s-nullable-string))
        (req "created_at" (s-nullable (s-timestamp)))))

(defun s-entity (&rest extra-properties)
  (apply #'s-object (append (entity-properties) extra-properties)))

(defun s-fact ()
  (s-object (req "id" (s-uuid))
            (req "cluster" (s-cluster-id))
            (req "subject" (s-qid))
            (req "predicate" (s-slug))
            (req "object" (s-object-ref (s-qid)))
            (req "status" (s-vocab 'fact-status))
            (req "asserted_by" (s-nullable-string))
            (req "source_ref" (s-nullable-string))
            (req "anchor_ids" (s-array (s-uuid)))
            (req "confidence" (s-unit-interval))
            (req "created_at" (s-nullable (s-timestamp)))
            (req "retracted_at" (s-nullable (s-timestamp)))
            (req "retraction_cause" (s-nullable (s-uuid)))))

(defun s-finding ()
  (s-object (req "kind" (s-vocab 'finding-kind))
            (req "cluster" (s-cluster-id))
            (req "severity" (s-vocab 'severity))
            (req "subjects" (s-array (s-qid)))
            (req "detail" (s-nullable (s-free-object)))))

(defun s-candidate ()
  (s-object (req "qid" (s-qid))
            (req "score" (s-unit-interval))
            (req "match_kind" (s-vocab 'match-kind))
            (req "matched_text" (s-nullable-string))))

(defun s-possible-duplicates ()
  (s-array (s-object (req "query" (s-text))
                     (req "candidates" (s-array (s-candidate))))))

(defun s-event ()
  (s-object (req "id" (s-uuid))
            (req "cluster" (s-cluster-id))
            (req "kind" (s-vocab 'event-kind))
            (req "actor" (s-nullable-string))
            (req "payload" (s-any))
            (req "created_at" (s-nullable (s-timestamp)))))

(defun envelope-properties ()
  (list (req "missing_expected_facets"
             (s-array (s-object (req "entity" (s-qid))
                                (req "type" (s-nullable (s-slug)))
                                (req "predicates" (s-array (s-slug))))))
        (req "frontier_stubs" (s-array (s-qid)))
        (req "active_contradictions" (s-array (s-finding)))
        (req "possible_duplicates" (s-possible-duplicates))))

(defun s-target-spec ()
  (s-object (req "slug" (s-slug))
            (req "meta_kind" (s-vocab 'meta-kind))
            (req "canonical_name" (s-text))
            (opt "summary" (s-string))))

(defun s-invariant-spec ()
  (s-object (req "slug" (s-slug))
            (req "statement" (s-text))
            (req "invariant_family" (s-vocab 'invariant-family))
            (req "applies_to" (s-array (s-ref) :min-items 1))
            (opt "resolves" (s-array (s-qid) :min-items 2))))

(defun s-conflict ()
  (s-object (req "family" (s-vocab 'invariant-family))
            (req "invariants" (s-array (s-qid)))
            (req "resolution" (s-nullable (s-qid)))))

(defun s-justification-alternative ()
  (s-object (req "id" (s-nullable (s-uuid)))
            (req "enabled" (s-boolean))
            (req "support" (s-nullable (s-vocab 'support-type)))
            (req "mnemonic" (s-nullable-string))
            (req "rule" (s-nullable-string))
            (req "source" (s-nullable-string))
            (req "antecedents" (s-array (s-text)))
            (opt "out_antecedents" (s-array (s-text)))))

(defun s-justification-tree-node ()
  (s-object (req "fact_id" (s-text))
            (req "status" (s-nullable (s-vocab 'fact-status)))
            (opt "label" (s-enum '("in" "out" "unknown")))
            (req "support" (s-nullable (s-vocab 'support-type)))
            (opt "mnemonic" (s-nullable-string))
            (req "rule" (s-nullable-string))
            (req "source" (s-nullable-string))
            (req "antecedents" (s-array (json-object "$ref" "#/$defs/justification_node")))
            (opt "out_antecedents" (s-array (json-object "$ref" "#/$defs/justification_node")))
            (opt "alternatives" (s-array (s-justification-alternative)))))

(defun s-nogood ()
  (s-object (req "kind" (s-vocab 'finding-kind))
            (req "mnemonic" (s-text))
            (req "subjects" (s-array (s-qid)))
            (opt "predicate" (s-slug))
            (req "conflicting_fact_ids" (s-array (s-uuid)))
            (req "culprit_fact_ids" (s-array (s-uuid)))
            (req "nogood_summary" (s-text))))

(defun s-rule ()
  (s-object (req "cluster" (s-cluster-id))
            (req "name" (s-slug))
            (req "direction" (s-vocab 'rule-direction))
            (req "importance" (s-number))
            (req "body" (s-any))
            (req "head" (s-any))
            (req "enabled" (s-boolean))
            (req "description" (s-nullable-string))
            (req "created_by" (s-nullable-string))
            (req "created_at" (s-nullable (s-timestamp)))))

(defun s-clause-ast ()
  (json-object "anyOf" (vector (s-free-object) (s-array (s-free-object)))))

(defun s-order-by-item ()
  (json-object "anyOf"
               (vector (s-string :pattern "^\\?[A-Za-z0-9_-]+$")
                       (s-object (req "var" (s-string :pattern "^\\?[A-Za-z0-9_-]+$"))
                                 (opt "direction" (s-enum '("asc" "desc" "ascending" "descending") :default "asc"))))))

(defun s-operator () (s-vocab 'derivation-operator))

(defun s-operator-or-inherited ()
  (s-nullable (s-enum (append (vocabulary-strings 'derivation-operator) (list "inherited")))))

(defun operator-rule (operator then)
  (json-object "if" (json-object "properties" (json-object "operator" (json-object "const" operator))
                                 "required" (vector "operator"))
               "then" then))

(defun derivation-operator-rules ()
  (vector
   (operator-rule "borrow" (json-object "required" (vector "target")))
   (operator-rule "adapt" (json-object "required" (vector "target")
                                       "anyOf" (vector (json-object "required" (vector "dropped_invariants"))
                                                       (json-object "required" (vector "added_invariants")))))
   (operator-rule "split" (json-object "required" (vector "targets")))
   (operator-rule "merge" (json-object "required" (vector "target" "added_invariants")
                                       "properties"
                                       (json-object "source_entities" (json-object "minItems" 2)
                                                    "added_invariants"
                                                    (json-object "contains"
                                                                 (json-object "required" (vector "resolves"))))))
   (operator-rule "rename" (json-object "required" (vector "target")))
   (operator-rule "bridge-new" (json-object "required" (vector "target" "connects")))
   (operator-rule "subsumed" (json-object "required" (vector "by")))
   (operator-rule "defer" (json-object "required" (vector "until")))
   (operator-rule "drop" (json-object "required" (vector "reason")))))

;;; Registry

(defstruct (tool-definition (:conc-name tool-) (:copier nil))
  (name "" :type string)
  (description "" :type string)
  (modes '() :type list)
  (write-p nil :type boolean)
  (input-builder nil :type function)
  (output-schema nil))

(defvar *tool-definitions* '()
  "Tool definitions in ACTION_PLAN §2.4 table order.")

(defun root-schema (schema)
  (with-keys schema "$schema" +json-schema-dialect+))

(defun register-tool (name modes description input output &key write-p)
  (dolist (mode modes) (check-vocab 'tool-mode mode :field "mode"))
  (let ((tool (make-tool-definition
               :name name :description description :modes modes :write-p (and write-p t)
               :input-builder (if (functionp input)
                                  (lambda (mode) (root-schema (funcall input mode)))
                                  (let ((schema (root-schema input))) (lambda (mode) (declare (ignore mode)) schema)))
               :output-schema (root-schema output)))
        (existing (position name *tool-definitions* :key #'tool-name :test #'string=)))
    (if existing
        (setf (nth existing *tool-definitions*) tool)
        (setf *tool-definitions* (append *tool-definitions* (list tool))))
    tool))

(defmacro define-tool (name (&rest modes) description &key input output write-p)
  `(register-tool ,name ',modes ,description ,input ,output :write-p ,write-p))

(defun mode-layer-kind (mode)
  (ecase (check-vocab 'tool-mode mode :field "mode")
    (:general :general)
    (:catalog :source-catalog)
    (:synthesize :synthesis)
    (:design :app-design)))

(defun all-tools () (copy-list *tool-definitions*))

(defun all-tool-names () (mapcar #'tool-name *tool-definitions*))

(defun tool-visible-p (tool mode)
  (and (member mode (tool-modes tool)) t))

(defun tools-for-mode (mode)
  (check-vocab 'tool-mode mode :field "mode")
  (remove-if-not (lambda (tool) (tool-visible-p tool mode)) *tool-definitions*))

(defun tool-names-for-mode (mode)
  (mapcar #'tool-name (tools-for-mode mode)))

(defun find-tool (name &optional mode)
  "The tool named NAME, or NIL; with MODE, NIL unless the tool is visible in MODE."
  (let ((tool (find name *tool-definitions* :key #'tool-name :test #'string=)))
    (and tool (or (null mode) (tool-visible-p tool mode)) tool)))

(defun tool-input-schema (tool &optional mode)
  "Input schema; for create_cluster, MODE narrows layer_kind to that mode's layer."
  (funcall (tool-input-builder tool) mode))

(defun tool-descriptor (tool mode)
  (json-object "name" (tool-name tool)
               "description" (tool-description tool)
               "inputSchema" (tool-input-schema tool mode)
               "outputSchema" (tool-output-schema tool)))

(defun tools-list-result (mode)
  (json-object "tools" (map 'vector (lambda (tool) (tool-descriptor tool mode)) (tools-for-mode mode))))

;;; 1a–11: baseline tools

(define-tool "list_clusters" (:general :catalog :synthesize :design)
  "List clusters, optionally of one layer."
  :input (s-object (opt "layer_kind" (s-vocab 'layer-kind)))
  :output (s-object (req "clusters" (s-array (s-cluster-info)))))

(define-tool "create_cluster" (:general :catalog :synthesize :design)
  "Create a cluster. The endpoint mode fixes layer_kind. A synthesis id without @rev creates @rev1."
  :write-p t
  :input (lambda (mode)
           (s-object (req "id" (s-cluster-id))
                     (req "description" (s-text))
                     (req "layer_kind" (s-vocab 'layer-kind :only (if mode (list (mode-layer-kind mode)) +layer-kinds+)))
                     (opt "prefix" (s-string :pattern "^[a-z][a-z0-9-]{0,31}$"))
                     (opt "imports" (s-array (s-cluster-id)))
                     (opt "profile" (s-object (req "name" (s-text))
                                              (req "source_weights" (s-weights))
                                              (opt "design_axes" (s-free-object))))
                     (opt "cq_packs" (s-array (s-text)))
                     (opt "allow_draft_imports" (s-boolean :default nil))))
  :output (s-object (req "cluster" (s-cluster-info))))

(define-tool "resolve_entity" (:general :catalog :synthesize :design)
  "Find the canonical entity for a name, or ranked near-duplicates, before creating one."
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "name" (s-text))
                   (opt "aliases" (s-array (s-text)))
                   (opt "type" (s-slug))
                   (opt "limit" (s-integer :minimum 1 :maximum 20 :default 5))
                   (opt "include_tombstoned" (s-boolean :default nil)))
  :output (s-object (req "exact" (s-nullable (s-qid)))
                    (req "candidates" (s-array (s-candidate)))
                    (req "resolver" (s-enum '("lexical" "embedding" "union")))
                    (req "degraded" (s-boolean))))

(define-tool "define_type" (:general :catalog :design)
  "Create or extend a schema card: parent type(s) and expected predicates with cardinality and typing."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "type" (s-slug))
                   (opt "parent_type" (s-slug))
                   (opt "parent_types" (s-array (s-slug)))
                   (opt "meta_kind" (s-vocab 'meta-kind))
                   (opt "expected_version" (s-count))
                   (req "expected_predicates"
                        (s-array (s-object (req "slug" (s-slug))
                                           (req "cardinality" (s-vocab 'cardinality))
                                           (req "value_kind" (s-vocab 'value-kind))
                                           (opt "inverse" (s-slug))
                                           (opt "description" (s-string))
                                           (opt "literal_datatype" (s-vocab 'literal-datatype))
                                           (opt "domain_types" (s-array (s-slug)))
                                           (opt "range_types" (s-array (s-slug)))
                                           (opt "allowed_values" (s-array (s-string)))
                                           (opt "unique" (s-boolean))
                                           (opt "read_only" (s-boolean))
                                           (opt "default_value" (s-any)))
                                 :min-items 1)))
  :output (s-object (req "type" (s-slug))
                    (req "inherited_expected" (s-array (s-slug)))
                    (req "cluster_version" (s-count))))

(define-tool "tell" (:general :catalog :design)
  "Assert facts. Returns new fact ids plus missing facets, frontier stubs, contradictions and possible duplicates."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "facts" (s-array (s-assertion) :min-items 1 :max-items 200))
                   (req "source_ref" (s-text))
                   (opt "entities" (s-array (s-entity-spec)))
                   (opt "confidence" (s-unit-interval 1))
                   (opt "source_anchor_keys" (s-array (s-text)))
                   (opt "on_conflict" (s-vocab 'on-conflict-policy :default "dispute"))
                   (opt "expected_version" (s-count)))
  :output (apply #'s-object
                 (req "fact_ids" (s-array (s-uuid)))
                 (req "created_entities" (s-array (s-qid)))
                 (req "cluster_version" (s-count))
                 (envelope-properties)))

(define-tool "untell" (:general :catalog :synthesize :design)
  "Retract a fact and cascade to facts that depended only on it."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "fact_id" (s-uuid))
                   (req "reason" (s-text))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "retracted" (s-uuid))
                    (req "cascaded" (s-array (s-uuid)))
                    (req "cluster_version" (s-count))))

(define-tool "mutate" (:general :catalog :design)
  "Atomically retract facts, create or update entity metadata, and assert new facts in one compare-and-swap commit."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (opt "expected_version" (s-count))
                   (opt "source_ref" (s-text))
                   (opt "source_anchor_keys" (s-array (s-text)))
                   (opt "untells" (s-array (s-untell-spec)))
                   (opt "entities" (s-array (s-mutate-entity-spec)))
                   (opt "facts" (s-array (s-assertion) :max-items 200))
                   (opt "on_conflict" (s-vocab 'on-conflict-policy :default "dispute")))
  :output (apply #'s-object
                 (req "retracted" (s-array (s-uuid)))
                 (req "cascaded" (s-array (s-uuid)))
                 (req "fact_ids" (s-array (s-uuid)))
                 (req "created_entities" (s-array (s-qid)))
                 (req "updated_entities" (s-array (s-qid)))
                 (req "cluster_version" (s-count))
                 (envelope-properties)))

(define-tool "unjustify" (:general)
  "Selectively disable one justification record without permanently retracting its fact."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "justification_id" (s-uuid))
                   (req "reason" (s-text))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "fact_id" (s-uuid))
                    (req "justification_id" (s-uuid))
                    (req "fact_status" (s-vocab 'fact-status))
                    (req "retracted_facts" (s-array (s-uuid)))
                    (req "remaining_justifications" (s-count))
                    (req "cluster_version" (s-count))))

(define-tool "ask" (:general :catalog :synthesize :design)
  "Exhaustive fact retrieval by single-triple pattern or multi-triple ?var clauses; never truncated unless limit is given."
  :input (with-keys (s-object (req "cluster" (s-cluster-id))
                              (opt "pattern" (s-object (opt "subject" (s-ref))
                                                       (opt "predicate" (s-slug))
                                                       (opt "object" (s-object-ref (s-ref)))
                                                       (opt "subject_type" (s-slug))))
                              (opt "clauses" (s-clause-ast))
                              (opt "include_inferred" (s-boolean :default t))
                              (opt "include_subtypes" (s-boolean :default t))
                              (opt "include_retracted" (s-boolean :default nil))
                              (opt "include_tombstoned" (s-boolean :default nil))
                              (opt "include_imports" (s-boolean :default nil))
                              (opt "include_proofs" (s-boolean :default nil))
                              (opt "do_backward_rules" (s-boolean :default t))
                              (opt "limit" (s-integer :minimum 1)))
           "anyOf" (vector (json-object "required" (vector "pattern"))
                           (json-object "required" (vector "clauses"))))
  :output (s-object (req "facts" (s-array (s-fact)))
                    (opt "bindings" (s-array (s-free-object)))
                    (opt "proofs" (s-free-object))
                    (req "total" (s-count))))

(define-tool "query" (:general)
  "Unified multi-triple ?var query engine with and/or/not/optional, Statice/Joshua filters, virtual type/meta_kind/absent predicates, order_by, pagination, cross-cluster imports, and proof trees."
  :input (with-keys (s-object (req "cluster" (s-cluster-id))
                              (opt "clauses" (s-clause-ast))
                              (opt "where" (s-clause-ast))
                              (opt "select" (s-array (s-string :pattern "^\\?[A-Za-z0-9_-]+$")))
                              (opt "order_by" (s-array (s-order-by-item)))
                              (opt "limit" (s-integer :minimum 0))
                              (opt "offset" (s-integer :minimum 0 :default 0))
                              (opt "count_only" (s-boolean :default nil))
                              (opt "include_inferred" (s-boolean :default t))
                              (opt "include_subtypes" (s-boolean :default t))
                              (opt "include_imports" (s-boolean :default nil))
                              (opt "include_proofs" (s-boolean :default nil))
                              (opt "do_backward_rules" (s-boolean :default t))
                              (opt "include_tombstoned" (s-boolean :default nil)))
           "anyOf" (vector (json-object "required" (vector "clauses"))
                           (json-object "required" (vector "where"))))
  :output (s-object (req "bindings" (s-array (s-free-object)))
                    (req "total" (s-count))
                    (req "variables" (s-array (s-text)))))

(define-tool "list_all" (:general :catalog :synthesize :design)
  "Every entity of a type, optionally only those missing expected facets."
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "type" (s-slug))
                   (opt "include_subtypes" (s-boolean :default t))
                   (opt "only_incomplete" (s-boolean :default nil))
                   (opt "include_tombstoned" (s-boolean :default nil)))
  :output (s-object (req "entities" (s-array (s-entity (req "missing_facets" (s-array (s-slug))))))
                    (req "total" (s-count))))

(define-tool "get_frontier" (:general :catalog :synthesize)
  "Referenced-but-undefined stub entities."
  :input (s-object (req "cluster" (s-cluster-id)))
  :output (s-object (req "stubs" (s-array (s-object (req "qid" (s-qid))
                                                    (req "referenced_by" (s-array (s-uuid)))
                                                    (opt "inferred_meta_kind" (s-vocab 'meta-kind)))))
                    (req "total" (s-count))))

(define-tool "get_gaps" (:general :catalog :synthesize :design)
  "Current findings: missing facets, contradictions, coverage and synthesis gaps."
  :input (s-object (req "cluster" (s-cluster-id))
                   (opt "target" (s-ref))
                   (opt "kinds" (s-array (s-vocab 'finding-kind))))
  :output (s-object (req "findings" (s-array (s-finding)))
                    (req "counts" (s-map (s-count) :key-schema (s-vocab 'finding-kind)))))

(define-tool "explain" (:general :catalog :synthesize :design)
  "Provenance and justification tree of one fact."
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "fact_id" (s-uuid)))
  :output (with-keys (s-object (req "fact" (s-fact))
                               (req "tree" (json-object "$ref" "#/$defs/justification_node"))
                               (opt "nogoods" (s-array (s-nogood))))
            "$defs" (json-object "justification_node" (s-justification-tree-node))))

(define-tool "get_review_feed" (:general)
  "Append-only activity stream for human review tooling."
  :input (s-object (opt "since" (s-timestamp))
                   (opt "cluster" (s-cluster-id))
                   (opt "limit" (s-integer :minimum 1 :maximum 1000 :default 200)))
  :output (s-object (req "events" (s-array (s-event)))
                    (req "next_since" (s-nullable (s-timestamp)))))

(define-tool "import_cluster" (:general)
  "Import or restore a cluster from JSONL, Statice logical dump, or Joshua S-expression derivations."
  :write-p t
  :input (with-keys (s-object (req "cluster" (s-cluster-id))
                              (opt "jsonl" (s-text))
                              (opt "data" (s-text))
                              (opt "format" (s-vocab 'import-format :default "jsonl"))
                              (opt "if_exists" (s-vocab 'import-if-exists :default "error")))
                    "anyOf" (vector (json-object "required" (vector "jsonl"))
                                    (json-object "required" (vector "data"))))
  :output (s-object (req "cluster" (s-cluster-info))
                    (req "imported_counts"
                         (s-object (req "entities" (s-count))
                                   (req "facts" (s-count))
                                   (req "justifications" (s-count))
                                   (req "schema_cards" (s-count))
                                   (req "predicate_defs" (s-count))
                                   (req "anchors" (s-count))
                                   (opt "rules" (s-count))))))

(define-tool "define_rule" (:general)
  "Create or update a persisted declarative cluster rule (:backward or :forward)."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "name" (s-slug))
                   (opt "direction" (s-vocab 'rule-direction :default "backward"))
                   (opt "importance" (s-number :default 0))
                   (req "body" (s-clause-ast))
                   (req "head" (s-clause-ast))
                   (opt "enabled" (s-boolean :default t))
                   (opt "description" (s-string))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "rule" (s-rule))
                    (req "cluster_version" (s-count))
                    (req "derived_fact_count" (s-count))))

(define-tool "list_rules" (:general)
  "List persisted declarative rules on a cluster."
  :input (s-object (req "cluster" (s-cluster-id))
                   (opt "direction" (s-vocab 'rule-direction))
                   (opt "enabled_only" (s-boolean :default nil)))
  :output (s-object (req "rules" (s-array (s-rule)))
                    (req "total" (s-count))))

(define-tool "undefine_rule" (:general)
  "Remove a persisted declarative rule from a cluster."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "name" (s-slug))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "deleted" (s-slug))
                    (req "cluster_version" (s-count))))

(defun s-predicate-update-spec ()
  (s-object (req "slug" (s-slug))
            (opt "cardinality" (s-vocab 'cardinality))
            (opt "value_kind" (s-vocab 'value-kind))
            (opt "inverse" (s-nullable (s-slug)))
            (opt "description" (s-nullable-string))
            (opt "literal_datatype" (s-nullable (s-vocab 'literal-datatype)))
            (opt "domain_types" (s-array (s-slug)))
            (opt "range_types" (s-array (s-slug)))
            (opt "allowed_values" (s-array (s-string)))
            (opt "unique" (s-boolean))
            (opt "read_only" (s-boolean))
            (opt "default_value" (s-any))))

(define-tool "delete_entity" (:general)
  "Soft-delete (tombstone) an entity, rejecting or atomically retracting live referencing facts."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "qid" (s-ref))
                   (opt "on_references" (s-vocab 'on-references-policy :default "reject"))
                   (opt "reason" (s-text))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "deleted" (s-qid))
                    (req "tombstoned" (s-boolean))
                    (req "retracted_facts" (s-array (s-uuid)))
                    (req "cascaded" (s-array (s-uuid)))
                    (req "cluster_version" (s-count))))

(define-tool "rename_entity" (:general)
  "Atomically rename an entity slug/QID and cascade updates across local facts and alignments."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "old_slug" (s-ref))
                   (req "new_slug" (s-slug))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "old_qid" (s-qid))
                    (req "new_qid" (s-qid))
                    (req "entity" (s-entity))
                    (req "updated_facts" (s-count))
                    (req "updated_alignments" (s-count))
                    (req "cluster_version" (s-count))))

(define-tool "update_type" (:general)
  "Evolve a schema card and predicate definitions, with optional dry-run preview returning diff and impact."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "type" (s-slug))
                   (opt "parent_type" (s-nullable (s-slug)))
                   (opt "parent_types" (s-array (s-slug)))
                   (opt "meta_kind" (s-vocab 'meta-kind))
                   (opt "expected_predicates"
                        (s-array (json-object "anyOf" (vector (s-slug) (s-predicate-update-spec)))))
                   (opt "remove_predicates" (s-array (s-slug)))
                   (opt "predicates" (s-array (s-predicate-update-spec)))
                   (opt "preview" (s-boolean :default nil))
                   (opt "expected_version" (s-count)))
  :output (s-object (req "type" (s-slug))
                    (req "preview" (s-boolean))
                    (req "applied" (s-boolean))
                    (req "diff" (s-free-object))
                    (req "affected_entities" (s-count))
                    (req "affected_facts" (s-count))
                    (req "inherited_expected" (s-array (s-slug)))
                    (req "cluster_version" (s-count))))

;;; 12–16: Layer 1 cataloging tools

(define-tool "seed_source_anchors" (:general :catalog)
  "Bulk-load mechanical source anchors as uncataloged."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "anchors" (s-array (s-object (req "anchor_key" (s-text))
                                                     (req "kind" (s-vocab 'anchor-kind))
                                                     (req "locator" (s-text))
                                                     (opt "title" (s-string)))
                                           :min-items 1 :max-items 5000)))
  :output (s-object (req "inserted" (s-count))
                    (req "already_present" (s-count))
                    (req "total_uncataloged" (s-count))))

(define-tool "catalog_entity" (:catalog)
  "Catalog one concept, relation, invariant or operation against its source anchors."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "meta_kind" (s-vocab 'meta-kind :only '(:concept :relation :invariant :operation)))
                   (req "slug" (s-slug))
                   (opt "canonical_name" (s-text))
                   (opt "aliases" (s-array (s-text)))
                   (opt "summary" (s-string))
                   (req "facets" (let ((scalar (json-object "type" (vector "string" "number" "boolean"))))
                                   (s-map (json-object "anyOf" (vector scalar (s-array scalar)))
                                          :key-schema (s-slug))))
                   (opt "relations" (s-array (s-object (req "predicate" (s-slug))
                                                       (req "target" (s-ref)))))
                   (req "source_anchor_keys" (s-array (s-text) :min-items 1)))
  :output (s-object (req "entity" (s-entity))
                    (req "fact_ids" (s-array (s-uuid)))
                    (req "new_frontier_stubs" (s-array (s-qid)))
                    (req "missing_pillar_facets" (s-array (s-slug)))
                    (req "remaining_uncataloged_anchors" (s-count))
                    (req "possible_duplicates" (s-possible-duplicates))
                    (req "cluster_version" (s-count))))

(define-tool "mark_anchor_out_of_scope" (:general :catalog)
  "Mark anchors out of scope with a rationale; logged to the review feed."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id))
                   (req "anchor_keys" (s-array (s-text) :min-items 1))
                   (req "rationale" (s-string :min-length 20)))
  :output (s-object (req "updated" (s-count))
                    (req "remaining_uncataloged" (s-count))))

(define-tool "resolve_competency_question" (:catalog)
  "Answer a competency question with a connected fact subgraph, or mark it unsupported with anchored rationale."
  :write-p t
  :input (with-keys (s-object (req "cluster" (s-cluster-id))
                              (req "cq_code" (s-text))
                              (opt "supporting_fact_ids" (s-array (s-uuid) :min-items 1))
                              (opt "not_supported_rationale" (s-text))
                              (opt "source_anchor_keys" (s-array (s-text) :min-items 1)))
           "oneOf" (vector (json-object "required" (vector "supporting_fact_ids")
                                        "not" (json-object "required" (vector "not_supported_rationale")))
                           (json-object "required" (vector "not_supported_rationale" "source_anchor_keys")
                                        "not" (json-object "required" (vector "supporting_fact_ids")))))
  :output (s-object (req "status" (s-vocab 'cq-status))
                    (req "connected" (s-boolean))
                    (req "missing_meta_kinds" (s-array (s-vocab 'meta-kind)))))

(define-tool "check_catalog_gate" (:catalog)
  "Evaluate the four catalog readiness counters; ready only when all are zero."
  :write-p t
  :input (s-object (req "cluster" (s-cluster-id)))
  :output (s-object (req "gate_status" (s-vocab 'gate-status))
                    (req "counters" (s-object (req "uncataloged_anchors" (s-count))
                                              (req "frontier_stubs" (s-count))
                                              (req "four_pillar_schema_gaps" (s-count))
                                              (req "unanswered_competency_questions" (s-count))))
                    (req "blocking_samples" (s-array (s-finding) :max-items 20))))

;;; 17–20: Layer 2 synthesis tools

(define-tool "record_alignment" (:synthesize)
  "Record a preference-neutral alignment between two source entities."
  :write-p t
  :input (s-object (req "synth_cluster" (s-cluster-id))
                   (req "left" (s-qid))
                   (req "right" (s-qid))
                   (req "alignment_rel" (s-vocab 'alignment-rel))
                   (opt "distinguishing_invariants" (s-array (s-qid)))
                   (opt "notes" (s-string)))
  :output (s-object (req "alignment_id" (s-uuid))
                    (req "cleared_findings" (s-count))
                    (req "remaining_unaligned_homonyms" (s-count))))

(define-tool "apply_derivation" (:synthesize)
  "Apply one of the nine derivation or disposition operators to source entities."
  :write-p t
  :input (with-keys (s-object (req "synth_cluster" (s-cluster-id))
                              (req "operator" (s-operator))
                              (req "source_entities" (s-array (s-qid) :min-items 1))
                              (req "rationale" (s-text))
                              (opt "target" (s-target-spec))
                              (opt "targets" (s-array (s-target-spec) :min-items 2))
                              (opt "connects" (s-array (s-qid) :min-items 2))
                              (opt "by" (s-array (s-qid) :min-items 1))
                              (opt "until" (s-text))
                              (opt "reason" (s-vocab 'drop-reason))
                              (opt "dropped_invariants" (s-array (s-qid)))
                              (opt "added_invariants" (s-array (s-invariant-spec)))
                              (opt "supersedes" (s-uuid)))
           "allOf" (derivation-operator-rules))
  :output (s-object (req "derivation_id" (s-uuid))
                    (req "lineage_id" (s-uuid))
                    (req "derived_entity_ids" (s-array (s-qid)))
                    (req "active_invariant_conflicts" (s-array (s-finding)))
                    (req "unaccounted_by_source_counts" (s-map (s-count) :key-schema (s-cluster-id)))
                    (req "unaligned_homonyms" (s-count))
                    (req "gate_status" (s-vocab 'gate-status))
                    (req "cluster_version" (s-count))))

(define-tool "reweight_synthesis_profile" (:synthesize)
  "Fork the next revision under new source weights and return the re-synthesis work queue."
  :write-p t
  :input (s-object (req "synth_cluster" (s-cluster-id))
                   (req "profile_name" (s-text))
                   (req "source_weights" (s-weights))
                   (opt "design_axes" (s-free-object)))
  :output (s-object (req "new_revision_id" (s-cluster-id))
                    (req "stale_derivations_to_review"
                         (s-array (s-object (req "derivation_id" (s-uuid))
                                            (req "lineage_id" (s-uuid))
                                            (req "operator" (s-operator))
                                            (req "source_entities" (s-array (s-qid)))
                                            (req "preferred_counterparts" (s-array (s-qid))))))
                    (req "high_weight_candidates_to_promote"
                         (s-array (s-object (req "source_entity" (s-qid))
                                            (req "current_operator" (s-nullable (s-operator)))
                                            (req "aligned_with" (s-qid))
                                            (req "alignment_rel" (s-vocab 'alignment-rel))
                                            (opt "derivation_id" (s-nullable (s-uuid))))))))

(define-tool "diff_synthesis" (:synthesize :design)
  "Deterministic structured diff between two synthesis revisions."
  :input (s-object (req "rev_a" (s-cluster-id))
                   (req "rev_b" (s-cluster-id)))
  :output (s-object
           (req "profile_delta" (s-map (s-pair (s-nullable (s-number)) (s-nullable (s-number)))
                                       :key-schema (s-cluster-id)))
           (req "promoted" (s-array (s-object (req "source_entity" (s-qid))
                                              (req "from_operator" (s-nullable (s-operator)))
                                              (req "to_operator" (s-operator))
                                              (req "target_entities" (s-array (s-qid)))
                                              (req "derivation_lineage_id" (s-uuid)))))
           (req "demoted" (s-array (s-object (req "source_entity" (s-qid))
                                             (req "from_operator" (s-nullable (s-operator)))
                                             (req "to_operator" (s-operator))
                                             (req "by" (s-array (s-qid))))))
           (req "operator_changed" (s-array (s-object (req "source_entity" (s-qid))
                                                      (req "from_operator" (s-operator-or-inherited))
                                                      (req "to_operator" (s-operator-or-inherited)))))
           (req "added_targets" (s-array (s-qid)))
           (req "removed_targets" (s-array (s-qid)))
           (req "invariants" (s-object (req "added" (s-array (s-qid)))
                                       (req "dropped" (s-array (s-qid)))
                                       (req "unchanged_count" (s-count))))
           (req "conflicts" (s-object (req "resolved" (s-array (s-conflict)))
                                      (req "newly_resolved" (s-array (s-conflict)))
                                      (req "carried" (s-array (s-conflict)))
                                      (req "introduced" (s-array (s-conflict)))
                                      (req "still_open" (s-array (s-conflict)))))
           (req "unaccounted" (s-object (req "rev_a" (s-count))
                                        (req "rev_b" (s-count))
                                        (req "rev_b_list" (s-array (s-qid)))))
           (req "impacted_design_entities"
                (s-array (s-object (req "cluster" (s-cluster-id))
                                   (req "entity" (s-qid))
                                   (req "via" (s-enum '("realizes" "tests-invariant")))
                                   (req "target" (s-qid))
                                   (req "status" (s-vocab 'fact-status)))))))

;;; 22: conflict components (contract 1.1.0)

(define-tool "suggest_merge" (:synthesize :design)
  "Group open invariant conflicts into connected components. Each component carries a ready-to-apply
apply_derivation skeleton whose added invariant resolves every component invariant, plus any other
invariant the new axiom would otherwise collide with."
  :input (s-object (req "synth_cluster" (s-cluster-id)))
  :output (s-object
           (req "synth_cluster" (s-cluster-id))
           (req "open_conflict_count" (s-count))
           (req "components"
                (s-array (s-object (req "id" (s-text))
                                   (req "families" (s-array (s-vocab 'invariant-family)))
                                   (req "invariants" (s-array (s-qid)))
                                   (req "conflict_count" (s-count))
                                   (req "source_entities" (s-array (s-qid)))
                                   (req "suggested_operator" (s-enum '("merge" "bridge-new")))
                                   (req "skeleton" (s-free-object)))))))
