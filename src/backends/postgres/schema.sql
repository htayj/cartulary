CREATE EXTENSION IF NOT EXISTS pg_trgm;
CREATE EXTENSION IF NOT EXISTS vector;

-- timestamptz columns support chronological queries. The companion wire text
-- retains the original offset and fractional precision for exact JSONL replay.
CREATE TABLE IF NOT EXISTS clusters (
    id text PRIMARY KEY,
    description text,
    prefix text,
    layer_kind text NOT NULL DEFAULT 'general' CHECK (layer_kind IN ('general', 'source-catalog', 'synthesis', 'app-design')),
    gate_status text NOT NULL DEFAULT 'draft' CHECK (gate_status IN ('draft', 'ready', 'stale-under-reweight', 'blocked')),
    version bigint NOT NULL DEFAULT 0 CHECK (version >= 0),
    last_commit uuid,
    parent_revision_id text REFERENCES clusters(id),
    imported_cluster_ids text[] NOT NULL DEFAULT '{}',
    created_at timestamptz,
    created_at_wire text
);

CREATE TABLE IF NOT EXISTS entities (
    qid text PRIMARY KEY,
    cluster_id text NOT NULL REFERENCES clusters(id),
    slug text NOT NULL,
    canonical_name text,
    aliases text[] NOT NULL DEFAULT '{}',
    summary text,
    type_slug text,
    meta_kind text NOT NULL DEFAULT 'general' CHECK (meta_kind IN ('concept', 'relation', 'invariant', 'operation', 'lifecycle-state', 'scenario', 'component', 'general')),
    is_stub boolean NOT NULL,
    tombstoned boolean NOT NULL DEFAULT false,
    created_by text,
    created_at timestamptz,
    created_at_wire text,
    CHECK (qid = cluster_id || '#' || slug),
    UNIQUE (cluster_id, qid)
);

ALTER TABLE entities ADD COLUMN IF NOT EXISTS tombstoned boolean NOT NULL DEFAULT false;

CREATE TABLE IF NOT EXISTS facts (
    id uuid PRIMARY KEY,
    cluster_id text NOT NULL REFERENCES clusters(id),
    subject text NOT NULL REFERENCES entities(qid) DEFERRABLE INITIALLY DEFERRED,
    predicate text NOT NULL,
    object_qid text REFERENCES entities(qid) DEFERRABLE INITIALLY DEFERRED,
    -- The wire literal object retains both the JSON value (including null) and its optional datatype.
    object_literal jsonb,
    status text NOT NULL CHECK (status IN ('active', 'retracted', 'disputed', 'human-verified', 'blocked')),
    asserted_by text,
    source_ref text,
    anchor_ids uuid[] NOT NULL DEFAULT '{}',
    confidence numeric NOT NULL CHECK (confidence BETWEEN 0 AND 1),
    created_at timestamptz,
    created_at_wire text,
    retracted_at timestamptz,
    retracted_at_wire text,
    retraction_cause uuid,
    CHECK (num_nonnulls(object_qid, object_literal) = 1),
    UNIQUE (cluster_id, id)
);

CREATE TABLE IF NOT EXISTS justifications (
    id uuid PRIMARY KEY,
    cluster_id text NOT NULL,
    fact_id uuid NOT NULL,
    support text NOT NULL CHECK (support IN ('source', 'human', 'rule', 'derivation')),
    rule_name text,
    antecedents text[] NOT NULL DEFAULT '{}',
    out_antecedents text[] NOT NULL DEFAULT '{}',
    detail jsonb,
    created_at timestamptz,
    created_at_wire text,
    FOREIGN KEY (cluster_id, fact_id) REFERENCES facts(cluster_id, id) DEFERRABLE INITIALLY DEFERRED
);

ALTER TABLE justifications ADD COLUMN IF NOT EXISTS out_antecedents text[] NOT NULL DEFAULT '{}';

CREATE TABLE IF NOT EXISTS schema_cards (
    cluster_id text NOT NULL REFERENCES clusters(id),
    type_slug text NOT NULL,
    parent_type_slug text,
    parent_type_slugs text[] NOT NULL DEFAULT '{}',
    meta_kind text NOT NULL DEFAULT 'general' CHECK (meta_kind IN ('concept', 'relation', 'invariant', 'operation', 'lifecycle-state', 'scenario', 'component', 'general')),
    expected_predicates text[] NOT NULL DEFAULT '{}',
    updated_at timestamptz,
    updated_at_wire text,
    PRIMARY KEY (cluster_id, type_slug)
);

ALTER TABLE schema_cards ADD COLUMN IF NOT EXISTS parent_type_slugs text[] NOT NULL DEFAULT '{}';

CREATE TABLE IF NOT EXISTS predicates (
    cluster_id text NOT NULL REFERENCES clusters(id),
    slug text NOT NULL,
    cardinality text NOT NULL CHECK (cardinality IN ('single', 'multi')),
    value_kind text NOT NULL CHECK (value_kind IN ('entity', 'literal')),
    inverse_slug text,
    description text,
    literal_datatype text CHECK (literal_datatype IN ('string', 'integer', 'decimal', 'boolean', 'date', 'json')),
    domain_types text[] NOT NULL DEFAULT '{}',
    range_types text[] NOT NULL DEFAULT '{}',
    allowed_values text[] NOT NULL DEFAULT '{}',
    is_unique boolean NOT NULL DEFAULT false,
    read_only boolean NOT NULL DEFAULT false,
    default_value jsonb,
    PRIMARY KEY (cluster_id, slug)
);

ALTER TABLE predicates ADD COLUMN IF NOT EXISTS literal_datatype text CHECK (literal_datatype IN ('string', 'integer', 'decimal', 'boolean', 'date', 'json'));
ALTER TABLE predicates ADD COLUMN IF NOT EXISTS domain_types text[] NOT NULL DEFAULT '{}';
ALTER TABLE predicates ADD COLUMN IF NOT EXISTS range_types text[] NOT NULL DEFAULT '{}';
ALTER TABLE predicates ADD COLUMN IF NOT EXISTS allowed_values text[] NOT NULL DEFAULT '{}';
ALTER TABLE predicates ADD COLUMN IF NOT EXISTS is_unique boolean NOT NULL DEFAULT false;
ALTER TABLE predicates ADD COLUMN IF NOT EXISTS read_only boolean NOT NULL DEFAULT false;
ALTER TABLE predicates ADD COLUMN IF NOT EXISTS default_value jsonb;

CREATE TABLE IF NOT EXISTS rules (
    cluster_id text NOT NULL REFERENCES clusters(id),
    name text NOT NULL,
    direction text NOT NULL DEFAULT 'backward' CHECK (direction IN ('backward', 'forward')),
    importance numeric NOT NULL DEFAULT 0,
    body jsonb NOT NULL,
    head jsonb NOT NULL,
    enabled boolean NOT NULL DEFAULT true,
    description text,
    created_by text,
    created_at timestamptz,
    created_at_wire text,
    PRIMARY KEY (cluster_id, name)
);

CREATE TABLE IF NOT EXISTS source_anchors (
    id uuid PRIMARY KEY,
    cluster_id text NOT NULL REFERENCES clusters(id),
    anchor_key text NOT NULL,
    kind text NOT NULL CHECK (kind IN ('manual-section', 'package-symbol', 'cli-schema', 'source-file')),
    locator text NOT NULL,
    title text,
    coverage_status text NOT NULL DEFAULT 'uncataloged' CHECK (coverage_status IN ('uncataloged', 'cataloged', 'out-of-scope')),
    scope_rationale text,
    UNIQUE (cluster_id, anchor_key)
);

CREATE TABLE IF NOT EXISTS competency_questions (
    id uuid PRIMARY KEY,
    domain_pack text NOT NULL,
    cq_code text NOT NULL UNIQUE,
    question_text text NOT NULL,
    required_meta_kinds text[] NOT NULL DEFAULT '{}'
);

CREATE TABLE IF NOT EXISTS cq_resolutions (
    cluster_id text NOT NULL REFERENCES clusters(id),
    cq_code text NOT NULL REFERENCES competency_questions(cq_code),
    status text NOT NULL CHECK (status IN ('unanswered', 'answered', 'not-supported-in-source')),
    supporting_fact_ids uuid[] NOT NULL DEFAULT '{}',
    rationale text,
    source_anchor_keys text[] NOT NULL DEFAULT '{}',
    updated_at timestamptz,
    updated_at_wire text,
    PRIMARY KEY (cluster_id, cq_code)
);

CREATE TABLE IF NOT EXISTS alignments (
    id uuid PRIMARY KEY,
    synth_cluster_id text NOT NULL REFERENCES clusters(id),
    left_qid text NOT NULL REFERENCES entities(qid) DEFERRABLE INITIALLY DEFERRED,
    right_qid text NOT NULL REFERENCES entities(qid) DEFERRABLE INITIALLY DEFERRED,
    alignment_rel text NOT NULL CHECK (alignment_rel IN ('equivalent-role', 'partial-analog', 'subsumes', 'complementary-layer', 'false-friend')),
    distinguishing_invariant_qids text[] NOT NULL DEFAULT '{}',
    notes text,
    asserted_by text,
    created_at timestamptz,
    created_at_wire text
);

CREATE TABLE IF NOT EXISTS synthesis_profiles (
    id uuid PRIMARY KEY,
    synth_cluster_id text NOT NULL REFERENCES clusters(id),
    profile_name text NOT NULL,
    source_weights jsonb NOT NULL,
    design_axes jsonb,
    active boolean NOT NULL DEFAULT true,
    created_at timestamptz,
    created_at_wire text
);

CREATE TABLE IF NOT EXISTS derivations (
    id uuid PRIMARY KEY,
    lineage_id uuid NOT NULL,
    synth_cluster_id text NOT NULL REFERENCES clusters(id),
    profile_id uuid NOT NULL REFERENCES synthesis_profiles(id) DEFERRABLE INITIALLY DEFERRED,
    operator text NOT NULL CHECK (operator IN ('borrow', 'adapt', 'split', 'merge', 'rename', 'bridge-new', 'subsumed', 'defer', 'drop')),
    source_qids text[] NOT NULL DEFAULT '{}',
    target_qids text[] NOT NULL DEFAULT '{}',
    dropped_invariant_qids text[] NOT NULL DEFAULT '{}',
    added_invariant_qids text[] NOT NULL DEFAULT '{}',
    by_qids text[] NOT NULL DEFAULT '{}',
    connects_qids text[] NOT NULL DEFAULT '{}',
    until text,
    drop_reason text CHECK (drop_reason IN ('wrong-paradigm', 'superseded', 'host-delegated', 'out-of-product-scope')),
    rationale text NOT NULL,
    jtms_fact_id uuid REFERENCES facts(id) DEFERRABLE INITIALLY DEFERRED,
    supersedes_id uuid REFERENCES derivations(id) DEFERRABLE INITIALLY DEFERRED,
    status text NOT NULL CHECK (status IN ('active', 'stale-needs-review', 'superseded')),
    created_by text,
    created_at timestamptz,
    created_at_wire text
);

CREATE TABLE IF NOT EXISTS review_events (
    id uuid PRIMARY KEY,
    cluster_id text NOT NULL REFERENCES clusters(id),
    kind text NOT NULL CHECK (kind IN ('cluster-created', 'tell', 'untell', 'entity-defined', 'anchors-seeded',
        'anchor-scoped', 'cq-resolved', 'gate-changed', 'alignment-recorded', 'derivation-applied', 'profile-reweighted')),
    actor text,
    payload jsonb,
    created_at timestamptz,
    created_at_wire text
);

CREATE TABLE IF NOT EXISTS entity_vectors (
    cluster_id text NOT NULL,
    qid text NOT NULL,
    model text NOT NULL,
    text_hash text NOT NULL,
    embedding vector(384) NOT NULL,
    PRIMARY KEY (cluster_id, model, qid),
    FOREIGN KEY (cluster_id, qid) REFERENCES entities(cluster_id, qid)
);

CREATE INDEX IF NOT EXISTS justifications_cluster_idx ON justifications (cluster_id, fact_id);
CREATE INDEX IF NOT EXISTS alignments_cluster_idx ON alignments (synth_cluster_id);
CREATE INDEX IF NOT EXISTS profiles_cluster_idx ON synthesis_profiles (synth_cluster_id);
CREATE INDEX IF NOT EXISTS derivations_lineage_idx ON derivations (synth_cluster_id, lineage_id);
CREATE INDEX IF NOT EXISTS review_events_cluster_idx ON review_events (cluster_id, created_at, id);
CREATE INDEX IF NOT EXISTS review_events_time_idx ON review_events (created_at, id);
CREATE INDEX IF NOT EXISTS idx_facts_cluster_subject ON facts (cluster_id, subject);
CREATE INDEX IF NOT EXISTS idx_facts_cluster_predicate ON facts (cluster_id, predicate);
CREATE INDEX IF NOT EXISTS idx_facts_cluster_object_qid ON facts (cluster_id, object_qid) WHERE object_qid IS NOT NULL;
CREATE INDEX IF NOT EXISTS idx_entities_cluster_type ON entities (cluster_id, type_slug);
