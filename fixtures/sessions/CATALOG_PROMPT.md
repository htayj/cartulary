# Stage 2 Source Cataloging Guide (`CATALOG_PROMPT.md`)

You are cataloging a **Layer-1 source cluster** (`layer_kind: "source-catalog"`) in Cartulary.

## Core Discipline (Layer-1 Rules)
1. **Four-Pillar Cataloging:** Every cataloged entity must have an explicit `meta_kind` (`concept`, `operation`, `invariant`, or `relation`) and complete pillar facets:
   - **`concept`:** `identity-basis`, `lifetime-owner`, `state-facets`, `structural-relations` (plus `root: true` for top-level concepts not owned inside another concept).
   - **`operation`:** `inputs`, `outputs`, `mutates` (use a `no-state-change` concept for pure read-only operations), `preconditions`, `postconditions`, `failure-modes`, `ordering-or-concurrency`.
   - **`invariant`:** `holds-over`, `invariant-family` (closed vocab: `cardinality-sharing`, `geometry-authority`, `dispatch-order`, `lifetime-decoupling`, `ordering`, `isolation`, `persistence`, `rendering`, `protocol`, `other`), `statement`, `enforced-by`, `violated-when`.
   - **`relation`:** `domain`, `range`, `cardinality` (`1:1`, `1:N`, `N:1`, `N:M`), `ownership-or-lifetime`, `inverse-name`.
2. **Real Source Grounding Only:** Every `catalog_entity`, `tell`, and `resolve_competency_question` MUST cite real seeded `source_anchor_keys` from `fixtures/anchors/<src>.json` and accurately reflect the pinned upstream source code/manual (never invent features or mix in another system's concepts).
3. **Zero Neglect:** Check `fixtures/neglect-probes.json` for your source! Every probe item MUST be cataloged as a non-stub entity with complete pillar facets (using the canonical slug from `neglect-probes.json` or an explicit alias), OR have its anchor marked out-of-scope with a concrete, defensible rationale that will pass independent audit (`W5.6`).
4. **Honest Out-of-Scope Rationales:** Large codebases/specs contain anchors genuinely outside the UI/terminal multiplexer core domain (e.g., build scripts, unrelated editing utilities, internal helper macros, color tables, postscript backend details). You may batch related non-multiplexer anchors in `mark_anchor_out_of_scope` ONLY with specific, honest, domain-grounded rationales—never sweep relevant multiplexer concepts, operations, invariants, or neglect-probe anchors out of scope!
5. **Recommended Order:**
   - Create cluster (`cq_packs: ["ui-multiplexer-core"]`) and seed all anchors from `fixtures/anchors/<src>.json`.
   - Group & mark genuinely out-of-scope anchors with concrete rationales.
   - Catalog core concepts, operations, invariants, and relations in four-pillar form (preferring `catalog_entity`), clearing frontier stubs as you go (`get_frontier`).
   - Run `get_gaps` repeatedly to clear `missing-behavioral-facets`, `missing-expected-facet`, `dangling-stub-frontier`, and `uncataloged-anchor`.
   - Resolve all 7 competency questions in `ui-multiplexer-core` (`resolve_competency_question`) LAST, citing the exact `supporting_fact_ids` from your cataloged entities (or `not_supported_rationale` + `source_anchor_keys` when the source genuinely lacks that capability).
   - Finish ONLY when `check_catalog_gate` returns `"gate_status": "ready"` with `4×0` counters!
