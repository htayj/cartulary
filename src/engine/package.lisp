(defpackage #:cartulary.engine
  (:use #:cl #:cartulary.core)
  (:export
   ;; wm read protocol & shared utilities
   #:live-fact-p #:object-ref-key #:fact-object-key #:as-item-list
   #:wm-entity #:wm-fact #:wm-facts-about #:wm-facts-referencing #:wm-facts-with-predicate
   #:wm-persisted-fact-p #:wm-derived-fact-p #:wm-predicate-def #:wm-schema-card
   #:wm-type-ancestors #:wm-type-descendants #:wm-entities-of-type
   #:wm-justification #:wm-justifications-of
   ;; kb & lifecycle
   #:knowledge-base #:make-kb #:kb-backend #:kb-resolver #:kb-max-retries #:kb-retry-count
   #:ensure-cluster-state #:refresh-cluster-state #:drop-cluster-state #:find-cluster
   #:with-cluster-lock #:with-read-state #:reset-cluster-snapshot
   #:assertion #:make-assertion #:assertion-subject #:assertion-predicate #:assertion-object
   #:parse-assertion #:parse-entity-spec #:parse-pattern
   #:list-clusters #:create-cluster #:define-type #:resolve-entity #:get-review-feed
   #:export-cluster-text #:attach-competency-packs #:*derivation-context*
   ;; cluster-state
   #:cluster-state #:state-snapshot #:state-cluster #:state-cluster-id #:state-version
   #:state-wm #:state-jtms #:state-term-index #:state-findings #:exact-matches
   #:cluster-gate-premises #:with-cluster-transaction #:commit-to-state
   #:check-revision-mutable #:check-expected-version #:cluster-superseded-by
   #:*forward-rule-materializer*
   ;; query & declarative rules
   #:logic-var-name #:eval-scalar-op #:walk-proof-steps #:*backward-rule-evaluator*
   #:*max-forward-rule-iterations* #:*max-forward-derived-facts*
   #:*max-backward-table-iterations* #:materialize-forward-rules
   ;; guards, inference & findings
   #:parse-assertions #:parse-optional-assertions #:parse-entity-specs #:parse-untell-specs
   #:untell-spec #:untell-spec-fact-id #:untell-spec-reason
   #:referenced-qids #:new-entity-qids #:check-predicate-constraints
   #:+design-meta-kinds+ #:+traceability-predicates+
   #:apply-jtms-retractions #:fact-antecedents #:inferred-fact-p #:frontier-stubs
   #:analyze-cluster-contradictions #:cluster-extra-contradictions
   ;; catalog (layer 1)
   #:+pillar-meta-kinds+ #:+pillar-predicates+ #:+pillar-facets+ #:+relation-cardinalities+
   #:pillar-type-slug #:pillar-facets #:pillar-predicate-defs #:pillar-schema-cards
   #:ensure-pillar-definitions #:pillar-missing-facets #:source-catalog-cluster-p
   #:+gate-finding-kinds+ #:uncataloged-anchors #:concept-ancestors #:signature-stub-meta-kinds
   #:+forbidden-catalog-predicates+ #:check-catalog-anchors #:check-catalog-assertions
   #:require-source-catalog #:seed-source-anchors #:mark-anchor-out-of-scope
   #:register-competency-pack #:find-competency-pack #:find-competency-question
   #:+ui-multiplexer-pack-name+ #:fact-subgraph-connected-p #:resolve-competency-question
   #:catalog-gate-counters #:check-catalog-gate #:catalog-entity
   ;; synthesis & app-design (layers 2 & 3)
   #:*homonym-head-terms* #:+inheriting-operators+ #:+disposition-operators+
   #:+promotion-alignment-rels+ #:+synthesis-gate-finding-kinds+ #:+weight-inversion-margin+
   #:source-catalog-imports #:accounting-derivations #:inherited-source-qids
   #:accounted-source-qids #:unaccounted-source-entities
   #:effective-invariants #:invariant-conflicts #:stale-derivations-to-review
   #:high-weight-candidates-to-promote #:deriving-derivations #:dangling-disposition-targets
   #:require-synthesis #:check-imported-entity #:record-alignment
   #:apply-derivation #:recompute-synthesis-gate #:synthesis-gate-counts
   #:unaccounted-by-source-counts #:reweight-synthesis-profile
   #:diff-synthesis #:suggest-merge #:conflict-components
   #:design-clusters-importing #:sync-design-gate-premises
   #:synthesis-target-changes #:impacted-design-entities))

(in-package #:cartulary.engine)
