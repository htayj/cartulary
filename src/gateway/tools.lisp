(in-package #:cartulary.gateway)

;;; Tool registry and all 32 agent tool definitions (22 baseline + 5 Layer 1 cataloging + 5 Layer 2 synthesis)
;;; as JSON Schema 2020-12 with per-mode visibility and :write-p flags.

;;; Registry

(defstruct (tool-definition (:conc-name tool-) (:copier nil))
  (name "" :type string)
  (description "" :type string)
  (modes '() :type list)
  (write-p nil :type boolean)
  (input-builder nil :type function)
  (output-schema nil))

(defvar *tool-definitions* '()
  "All registered Cartulary agent tool definitions in canonical order.")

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

;;; Baseline tools (22)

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
                   (req "expected_predicates" (s-array (s-predicate-spec) :min-items 1)))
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
                   (opt "entities" (s-array (s-entity-spec :require-canonical-name nil)))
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
  :input (with-keys (apply #'s-object
                           (req "cluster" (s-cluster-id))
                           (opt "pattern" (s-object (opt "subject" (s-ref))
                                                    (opt "predicate" (s-slug))
                                                    (opt "object" (s-object-ref (s-ref)))
                                                    (opt "subject_type" (s-slug))))
                           (opt "clauses" (s-clause-ast))
                           (opt "include_retracted" (s-boolean :default nil))
                           (opt "limit" (s-integer :minimum 1))
                           (query-flag-properties))
           "anyOf" (vector (json-object "required" (vector "pattern"))
                           (json-object "required" (vector "clauses"))))
  :output (s-object (req "facts" (s-array (s-fact)))
                    (opt "bindings" (s-array (s-free-object)))
                    (opt "proofs" (s-free-object))
                    (req "total" (s-count))))

(define-tool "query" (:general)
  "Unified multi-triple ?var query engine with and/or/not/optional, Statice/Joshua filters, virtual type/meta_kind/absent predicates, order_by, pagination, cross-cluster imports, and proof trees."
  :input (with-keys (apply #'s-object
                           (req "cluster" (s-cluster-id))
                           (opt "clauses" (s-clause-ast))
                           (opt "where" (s-clause-ast))
                           (opt "select" (s-array (s-logic-var)))
                           (opt "order_by" (s-array (s-order-by-item)))
                           (opt "limit" (s-integer :minimum 0))
                           (opt "offset" (s-integer :minimum 0 :default 0))
                           (opt "count_only" (s-boolean :default nil))
                           (query-flag-properties))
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
  "Import or restore a cluster from JSONL, Common Lisp snapshot, Statice logical dump, or Joshua S-expression derivations."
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
                        (s-array (json-object "anyOf" (vector (s-slug) (s-predicate-spec :update-p t)))))
                   (opt "remove_predicates" (s-array (s-slug)))
                   (opt "predicates" (s-array (s-predicate-spec :update-p t)))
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

;;; Layer 1 cataloging tools (5)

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

;;; Layer 2 synthesis tools (5)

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
