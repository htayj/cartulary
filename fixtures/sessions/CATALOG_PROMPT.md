# Stage 2 Source Cataloging Guide (`CATALOG_PROMPT.md`)

You are cataloging a **Layer-1 source cluster** (`layer_kind: "source-catalog"`) in Cartulary.

## Core Discipline (Layer-1 Rules — Matching `src/catalog/pillars.lisp`)
1. **Four-Pillar Cataloging:** Every cataloged entity must have an explicit `meta_kind` (`concept`, `operation`, `invariant`, or `relation`) and complete pillar facets:
   - **`concept`:** `identity-basis`, `lifetime-owner`, `state-facets`, `structural-relations` (plus `root: true` for top-level concepts; every concept must also be referenced by at least one operation and one invariant).
   - **`operation`:** `typed-inputs`, `mutates` (use a `no-state-change` concept for pure read-only operations), `preserves-invariants` (non-empty list of invariant slugs), `failure-or-edge-cases`.
   - **`invariant`:** `applies-to`, `invariant-family` (closed vocab: `cardinality-sharing`, `exclusivity`, `topology`, `geometry-authority`, `focus-vs-control`, `lifetime-decoupling`, `dispatch-order`), `statement`.
   - **`relation`:** `domain`, `range`, `cardinality` (`1:1`, `1:N`, `N:1`, `M:N`), `mutability`, `inverse-slug`.
2. **Real Source Grounding Only:** Every `catalog_entity`, `tell`, and `resolve_competency_question` MUST cite real seeded `source_anchor_keys` from `fixtures/anchors/<src>.json` and accurately reflect the pinned upstream source code/manual.
3. **Zero Neglect:** Every probe in `fixtures/neglect-probes.json` for your source MUST be cataloged as a non-stub entity with complete pillar facets, OR have its anchor marked out-of-scope with a concrete, defensible rationale that passes independent audit (`W5.6`).
4. **Honest Out-of-Scope Rationales:** Batch genuinely non-multiplexer anchors in `mark_anchor_out_of_scope` ONLY with specific, domain-grounded rationales—never sweep relevant multiplexer concepts, operations, invariants, or neglect-probe anchors out of scope.
5. **Recommended Order:**
   - Create cluster (`cq_packs: ["ui-multiplexer-core"]`) and seed all anchors from `fixtures/anchors/<src>.json`.
   - Group & mark genuinely out-of-scope anchors with concrete rationales.
   - Catalog core concepts, operations, invariants, and relations in four-pillar form, clearing frontier stubs (`get_frontier`) and blocking gaps (`get_gaps`).
   - Resolve all 7 competency questions in `ui-multiplexer-core` (`resolve_competency_question`) LAST.
   - Finish ONLY when `check_catalog_gate` returns `"gate_status": "ready"` with `4×0` counters.
