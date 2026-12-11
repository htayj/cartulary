(defpackage #:cartulary.core
  (:use #:cl)
  (:local-nicknames (#:jzon #:com.inuoe.jzon))
  (:export
   ;; vocab
   #:+contract-version+ #:+embedding-dimension+
   #:layer-kind #:+layer-kinds+ #:meta-kind #:+meta-kinds+
   #:fact-status #:+fact-statuses+ #:+live-fact-statuses+ #:fact-live-p
   #:derivation-operator #:+derivation-operators+
   #:alignment-rel #:+alignment-rels+ #:invariant-family #:+invariant-families+
   #:finding-kind #:+finding-kinds+ #:gate-status #:+gate-statuses+
   #:anchor-kind #:+anchor-kinds+ #:cardinality #:+cardinalities+
   #:value-kind #:+value-kinds+ #:support-type #:+support-types+
   #:rule-direction #:+rule-directions+
   #:coverage-status #:+coverage-statuses+ #:cq-status #:+cq-statuses+
   #:derivation-status #:+derivation-statuses+ #:severity #:+severities+
   #:drop-reason #:+drop-reasons+ #:literal-datatype #:+literal-datatypes+
   #:on-conflict-policy #:+on-conflict-policies+ #:tool-mode #:+tool-modes+
   #:on-references-policy #:+on-references-policies+
   #:import-format #:+import-formats+
   #:export-format #:+export-formats+ #:export-scope #:+export-scopes+
   #:match-kind #:+match-kinds+
   #:export-status #:+export-statuses+ #:export-encoding #:+export-encodings+
   #:export-anchor-mode #:+export-anchor-modes+
   #:export-justifications-mode #:+export-justifications-modes+
   #:statice-profile #:+statice-profiles+
   #:joshua-mode #:+joshua-modes+ #:joshua-tms #:+joshua-tms-models+
   #:import-if-exists #:+import-if-exists-policies+
   #:event-kind #:+event-kinds+
   #:vocabulary-members #:vocabulary-strings #:vocab-string #:vocab-member-p
   #:parse-vocab #:check-vocab
   ;; ids
   #:+cluster-id-pattern+ #:+slug-pattern+ #:+qid-pattern+ #:+ref-pattern+
   #:+uuid-pattern+ #:+uuid-v7-pattern+
   #:valid-cluster-id-p #:valid-slug-p #:valid-qid-p #:valid-ref-p #:valid-uuid-p #:uuid-v7-p
   #:check-cluster-id #:check-slug #:check-qid #:check-uuid
   #:make-qid #:parse-qid #:qid-cluster-id #:qid-slug #:resolve-ref
   #:cluster-id-revision #:cluster-id-base #:cluster-id-at-revision
   #:unix-time-ms #:unix-ms->timestamp #:now-timestamp #:make-uuid-v7 #:uuid-v7-unix-ms #:make-uuid-v5
   ;; conditions
   #:cartulary-error #:error-message
   #:condition-json-rpc-code #:condition-rest-status #:condition-data #:condition-wire-name
   #:validation-error #:validation-error-field
   #:duplicate-entity #:duplicate-entity-existing-qid
   #:not-found #:not-found-kind #:not-found-id
   #:cluster-not-found #:entity-not-found #:fact-not-found
   #:layer-boundary-violation #:layer-boundary-violation-cluster-id
   #:layer-boundary-violation-rule #:layer-boundary-violation-offending
   #:layer-boundary-violation-reason
   #:missing-source-anchor #:forbidden-predicate #:cross-layer-reference
   #:phantom-import #:freehand-target-noun #:untraceable-design-entity
   #:single-valued-conflict #:single-valued-conflict-predicate
   #:single-valued-conflict-subject #:single-valued-conflict-existing-fact-ids
   #:gate-not-ready #:gate-not-ready-cluster-id #:gate-not-ready-counters
   #:stale-cluster-version #:stale-cluster-version-expected #:stale-cluster-version-actual
   #:revision-immutable #:revision-immutable-cluster-id #:revision-immutable-superseded-by
   #:uniqueness-violation #:uniqueness-violation-predicate #:uniqueness-violation-subject
   #:uniqueness-violation-existing-subject #:uniqueness-violation-existing-fact-ids
   #:entity-referenced #:entity-referenced-qid #:entity-referenced-referencing-fact-ids
   #:backend-error #:backend-error-backend #:backend-error-cause
   #:invalid
   ;; record machinery
   #:record #:define-record #:validate-record #:kebab->snake
   #:record-spec-for #:record-spec-named #:record-spec-by-wire-name #:record-wire-name
   #:record-sort-key
   #:copy-field-value #:copy-record #:copy-record-with
   #:record-cluster-id #:check-record-cluster
   #:record-spec-name #:record-spec-wire-name #:record-spec-key-slots #:record-spec-fields
   #:field-slot #:field-accessor #:field-wire-key #:field-kind #:field-required
   ;; object refs
   #:literal-value-matches-datatype-p
   #:make-entity-object #:make-literal-object #:make-absent-object
   #:entity-object-p #:literal-object-p #:absent-object-p
   #:object-qid #:object-literal-value #:object-literal-datatype #:object-ref-p
   ;; clusters
   #:cluster #:cluster-id #:cluster-description #:cluster-prefix #:cluster-gate-status
   #:cluster-version #:cluster-parent-revision-id #:cluster-imported-cluster-ids
   #:cluster-last-commit #:cluster-created-at
   #:general-cluster #:source-catalog-cluster #:synthesis-cluster #:app-design-cluster
   #:cluster-layer-kind #:layer-kind-cluster-class #:make-cluster-instance
   ;; entity
   #:entity #:make-entity #:entity-qid #:entity-cluster-id #:entity-slug
   #:entity-canonical-name #:entity-aliases #:entity-summary #:entity-type-slug
   #:entity-meta-kind #:entity-stub-p #:entity-tombstoned-p #:entity-created-by #:entity-created-at
   ;; fact
   #:fact #:fact-id #:fact-cluster-id #:fact-subject #:fact-predicate #:fact-object
   #:fact-asserted-by #:fact-source-ref #:fact-anchor-ids #:fact-confidence
   #:fact-created-at #:fact-retracted-at #:fact-retraction-cause
   ;; justification
   #:justification #:justification-id #:justification-fact-id #:justification-support
   #:justification-rule-name #:justification-antecedents #:justification-out-antecedents
   #:justification-detail #:justification-created-at #:justification-disabled-p
   ;; schema cards, predicates & rules
   #:schema-card #:schema-card-cluster-id #:schema-card-type-slug
   #:schema-card-parent-type-slug #:schema-card-parent-type-slugs #:schema-card-parents
   #:schema-card-meta-kind #:schema-card-expected-predicates
   #:schema-card-updated-at
   #:predicate-def #:predicate-def-cluster-id #:predicate-def-slug #:predicate-def-cardinality
   #:predicate-def-value-kind #:predicate-def-inverse-slug #:predicate-def-description
   #:predicate-def-literal-datatype #:predicate-def-domain-types #:predicate-def-range-types
   #:predicate-def-allowed-values #:predicate-def-unique-p #:predicate-def-read-only-p
   #:predicate-def-default-value
   #:rule #:rule-cluster-id #:rule-name #:rule-direction #:rule-importance
   #:rule-body #:rule-head #:rule-enabled-p #:rule-description #:rule-created-by #:rule-created-at
   ;; layer 1
   #:source-anchor #:source-anchor-id #:source-anchor-cluster-id #:source-anchor-anchor-key
   #:source-anchor-kind #:source-anchor-locator #:source-anchor-title
   #:source-anchor-coverage-status #:source-anchor-scope-rationale
   #:competency-question #:competency-question-id #:competency-question-domain-pack
   #:competency-question-cq-code #:competency-question-question-text
   #:competency-question-required-meta-kinds
   #:competency-pack #:competency-pack-name #:competency-pack-questions
   #:cq-resolution #:cq-resolution-cluster-id #:cq-resolution-cq-code #:cq-resolution-status
   #:cq-resolution-supporting-fact-ids #:cq-resolution-rationale
   #:cq-resolution-source-anchor-keys #:cq-resolution-updated-at
   ;; layer 2
   #:alignment #:alignment-id #:alignment-synth-cluster-id #:alignment-left-qid
   #:alignment-right-qid #:alignment-alignment-rel #:alignment-distinguishing-invariant-qids
   #:alignment-notes #:alignment-asserted-by #:alignment-created-at
   #:synthesis-profile #:synthesis-profile-id #:synthesis-profile-synth-cluster-id
   #:synthesis-profile-profile-name #:synthesis-profile-source-weights
   #:synthesis-profile-design-axes #:synthesis-profile-active-p #:synthesis-profile-created-at
   #:derivation #:derivation-id #:derivation-lineage-id #:derivation-synth-cluster-id
   #:derivation-profile-id #:derivation-operator #:derivation-source-qids
   #:derivation-target-qids #:derivation-dropped-invariant-qids
   #:derivation-added-invariant-qids #:derivation-by-qids #:derivation-connects-qids
   #:derivation-until #:derivation-drop-reason #:derivation-rationale
   #:derivation-jtms-fact-id #:derivation-supersedes-id #:derivation-status
   #:derivation-created-by #:derivation-created-at
   ;; events
   #:event #:event-id #:event-cluster-id #:event-kind #:event-actor #:event-payload
   #:event-created-at
   ;; changeset
   #:+insert-record-types+ #:+upsert-record-types+ #:+update-ops+
   #:changeset #:make-changeset #:changeset-cluster-id #:changeset-expected-version
   #:changeset-commit-id #:changeset-agent-id #:changeset-created-at
   #:changeset-cluster-record #:changeset-inserts #:changeset-upserts #:changeset-updates
   #:changeset-empty-p #:changeset-insert #:changeset-upsert #:changeset-update
   #:check-entity-rename-bounds #:apply-entity-rename-to-record
   ;; snapshot
   #:+snapshot-record-slots+ #:snapshot-record-slot #:cluster-snapshot #:make-cluster-snapshot
   #:snapshot-cluster #:snapshot-entities #:snapshot-facts #:snapshot-justifications
   #:snapshot-schema-cards #:snapshot-predicate-defs #:snapshot-anchors
   #:snapshot-cq-resolutions #:snapshot-alignments #:snapshot-profiles
   #:snapshot-derivations #:snapshot-rules #:snapshot-version #:snapshot-cluster-id #:snapshot-records
   ;; storage-backend protocol
   #:storage-backend #:backend-open #:backend-close #:backend-reset
   #:list-cluster-records #:load-cluster-snapshot #:commit-changeset
   #:ensure-competency-pack #:list-events #:store-entity-vectors #:load-entity-vectors
   #:export-cluster #:write-snapshot #:replace-cluster-snapshot #:import-cluster
   #:register-cluster-change-listener #:unregister-cluster-change-listener #:notify-cluster-change
   ;; entity-resolver protocol
   #:entity-resolver #:resolver-name #:index-cluster #:note-entities
   #:drop-cluster-index #:resolve-candidates
   #:candidate #:candidate-qid #:candidate-score #:candidate-match-kind
   #:candidate-matched-text
   #:union-resolver #:union-resolver-members #:make-union-resolver
   ;; findings
   #:finding #:finding-cluster-id #:finding-severity #:finding-subjects
   #:finding-detail
   ;; protocol of inference
   #:tell #:untell #:mutate #:unjustify #:ask #:ask-continuations #:query
   #:define-rule #:list-rules #:undefine-rule
   #:delete-entity #:rename-entity #:update-type
   #:list-all #:explain #:get-gaps #:get-frontier
   #:derive-findings #:rule-packs
   ;; wire / json
   #:*json-escape-non-ascii*
   #:wire-form #:result->json
   #:json-object #:parse-json #:json-null-p #:write-json #:write-object-ref-json #:json-string #:snake->kebab
   #:encode-field-value #:decode-field-value #:record->json #:json->record
   ;; normalize & export
   #:*export-events* #:*rdf-escape-non-ascii*
   #:nfkc-lowercase #:normalize-term #:slugify
   #:encode-export-string #:prepare-export-snapshot
   #:snapshot->jsonl #:snapshot->jsonl-string #:jsonl->snapshot
   #:read-sexp-forms #:lisp-string-literal #:lisp-single-float-literal
   #:classify-literal-object #:sort-facts-canonically
   #:statice-dump->snapshot #:parse-joshua-derivations
   #:snapshot->statice #:snapshot->joshua
   #:lisp-hash-table #:snapshot->lisp #:lisp->snapshot
   ;; rdf terms & trig
   #:+meta+ #:+rdf+ #:+xsd+ #:cat #:cy #:rdf #:xsd #:entity-iri #:predicate-iri #:cluster-iri
   #:work-graph #:prov-graph #:vec-graph #:main-graph #:literal
   #:pn-base-p #:blank-char-p #:write-rdf-string #:write-term #:term-text #:write-spo
   #:camel-name #:class-iri #:resource #:record-graph #:field-predicate #:special-field-p
   #:encode-scalar-term #:object-term #:fact-spo #:record-quads #:quad-set
   #:spo-less-p #:turtle-prefix-p #:snapshot->trig))

(in-package #:cartulary.core)
