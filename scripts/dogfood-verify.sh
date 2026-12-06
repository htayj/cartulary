#!/usr/bin/env bash
# Verify the Stage 2 dogfood run against an existing gateway.
set -euo pipefail

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
url=${CARTULARY_URL:-http://127.0.0.1:7070}
url=${url%/}
diff_out=${DIFF_OUT:-/home/taylor/research/dogfood/diff.json}
fixture=$root/fixtures/neglect-probes.json
sources=(source/{common-term,herdr-core,clim-2,gnu-emacs,stumpwm})
rev1=synth/common-mux@rev1
rev2=synth/common-mux@rev2
design=design/common-mux-v0
stump=source/stumpwm
tmp=$(mktemp -d)
publish=
trap 'rm -rf -- "$tmp"; if [[ -n $publish ]]; then rm -f -- "$publish"; fi' EXIT

die() { printf 'FAIL %s\n' "$*" >&2; exit 1; }

http=(curl --silent --show-error --connect-timeout 10 --max-time 120
      -H 'Content-Type: application/json' -H "X-Cartulary-Agent: ${CARTULARY_AGENT:-dogfood-verifier}")

# scripts/cy prints reformatted bodies and hides HTTP statuses. Keep both wire
# bytes and status here, including error responses.
post() {
    "${http[@]}" --fail-with-body --data-binary "$2" "$url/$1"
}
rest() { post "api/tools/$1?mode=$2" "$3"; }
clusters() { rest list_clusters general '{}'; }
snapshot() {
    "${http[@]}" --fail "$url/api/clusters/$1/export?format=jsonl" > "$2"
}
check() {
    local label=$1 file=$2 expression=$3
    shift 3
    jq -e "$@" "$expression" "$file" > /dev/null || die "$label"
}
version() {
    clusters | jq -er --arg id "$1" '
        .clusters[] | select(.id == $id) | .version | numbers' || die "cannot read version of $1"
}

probe_source() {
    local id=$1 snap=$tmp/source.jsonl listings=$tmp/listings.jsonl type before after count
    local args
    args=$(jq -nc --arg id "$id" '{cluster:$id}')
    snapshot "$id" "$snap"
    before=$(jq -er 'select(.record=="cluster") | .version | numbers' "$snap")
    check "$id is not a ready source catalog" "$snap" '
        any(.[]; .record=="cluster" and .id==$id and .layer_kind=="source-catalog" and .gate_status=="ready")' -s --arg id "$id"

    # check_catalog_gate commits on a transition. Read the same five finding
    # kinds that catalog/gate.lisp groups into four counters, at a stable version.
    rest get_gaps catalog "$(jq -c '. + {kinds:["uncataloged-anchor","frontier-stub","four-pillar-gap",
        "missing-behavioral-facets","unanswered-cq"]}' <<< "$args")" > "$tmp/gaps"
    check "$id has blocking catalog findings: $(cat "$tmp/gaps")" "$tmp/gaps" '
        .findings == [] and (.counts | type=="object" and all(.[]; .==0))'

    # Use the complete export for entity coverage, including entities that a
    # pillar-only list_all would miss. Only live facts satisfy a relation.
    jq -se '
        def live: .status as $s | ["active","human-verified","disputed"] | index($s)!=null;
        (map(select(.record=="fact" and live)) | group_by(.subject) |
            map({key:.[0].subject,value:map(.predicate)}) | from_entries) as $predicates |
        map(select(.record=="entity")) |
        length>0 and all(.[];
            if .meta_kind==null then error("\(.qid) has no meta_kind")
            elif .meta_kind=="relation" then
                (["domain","range","cardinality"] - ($predicates[.qid] // [])) as $missing |
                if $missing==[] then true else error("\(.qid) lacks \($missing)") end
            else true end)' "$snap" >/dev/null || die "$id entity checks"

    jq -er --arg id "$id" '.sources[$id].probes | select(type=="array" and length>0) |
        if all(.[]; .qid==($id+"#"+.slug)) then . else error("invalid probe QID") end' "$fixture" > "$tmp/probes"
    jq -sr --slurpfile probes "$tmp/probes" '
        ($probes[0] | map(.qid)) as $ids |
        [.[] | select(.record=="entity" and (.qid as $q | $ids | index($q)!=null)) | .type | strings] |
        unique[]' "$snap" > "$tmp/types"
    : > "$listings"
    while IFS= read -r type; do
        rest list_all catalog "$(jq -c --arg type "$type" '. + {type:$type,include_subtypes:false}' <<< "$args")" |
            jq -c '.entities[]' >> "$listings"
    done < "$tmp/types"

    # Session fixtures map a probe to exact seeded keys even when the live
    # catalog omits the entity. A broad title/substring match is ambiguous.
    jq -sc --arg id "$id" '[.[] | select(.tool=="catalog_entity" and .status==200 and .arguments.cluster==$id)
        | .arguments | {qid:($id+"#"+.slug), keys:.source_anchor_keys}]' \
        "$root/fixtures/sessions/${id#source/}.jsonl" > "$tmp/probe-anchors"
    jq -en --slurpfile rows "$listings" --slurpfile probe_list "$tmp/probes" \
        --slurpfile catalog "$snap" --slurpfile mappings "$tmp/probe-anchors" '
        ($catalog | map(select(.record=="source-anchor")) | INDEX(.anchor_key)) as $anchors |
        ($anchors | map(select(.coverage_status=="cataloged")) | INDEX(.id)) as $cataloged |
        ([$catalog[] | select(.record=="fact" and
            (.status=="active" or .status=="human-verified" or .status=="disputed") and
            any(.anchor_ids[]; $cataloged[.]!=null)) | .subject] | INDEX(.)) as $anchored |
        all($probe_list[0][]; . as $probe |
            if $anchored[$probe.qid]!=null and
                any($rows[]; .qid==$probe.qid and .is_stub==false and .missing_facets==[]) then true
            else
                ([$mappings[0][] | select(.qid==$probe.qid) | .keys[]] | unique) as $keys |
                if ($keys|length)>0 and all($keys[]; $anchors[.] |
                    .coverage_status=="out-of-scope" and (.scope_rationale | type=="string" and test("\\S")))
                then true else error("\($probe.qid) lacks a complete catalog entry or justified scoped anchors") end
            end)' >/dev/null || die "$id neglect probes"
    after=$(version "$id")
    [[ $after == "$before" ]] || die "$id changed during probes (v$before to v$after)"
    count=$(jq length "$tmp/probes")
    printf 'PASS %s v%s, four zero gate counters, %s probes and all entity/relation checks\n' "$id" "$after" "$count"
}

probes() {
    local id
    for id in "${sources[@]}"; do probe_source "$id"; done
}

tools_hidden() {
    local mode=$1 visible=$2 hidden=$3
    post "mcp?mode=$mode" '{"jsonrpc":"2.0","id":1,"method":"tools/list","params":{}}' > "$tmp/tools"
    check "$mode tool visibility" "$tmp/tools" '
        .result.tools | map(.name) as $names |
        ($names | index($visible)!=null) and all($hidden[]; . as $tool | $names | index($tool)==null)' \
        --arg visible "$visible" --argjson hidden "$hidden"
}

reject() {
    local id=$1 mode=$2 tool=$3 args=$4 expected=$5 condition=$6 before after status
    before=$(version "$id")
    status=$("${http[@]}" --output "$tmp/rejection" --write-out '%{http_code}' \
        --data-binary "$args" "$url/api/tools/$tool?mode=$mode")
    after=$(version "$id")
    [[ $after == "$before" ]] || die "$tool/$condition changed $id (v$before to v$after)"
    [[ $status == "$expected" ]] || die "$tool expected HTTP $expected/$condition, got $status: $(cat "$tmp/rejection")"
    check "$tool expected $condition: $(cat "$tmp/rejection")" "$tmp/rejection" \
        '.error.condition==$condition' --arg condition "$condition"
    printf 'PASS %s %s, HTTP %s %s, %s v%s\n' "$mode" "$tool" "$status" "$condition" "$id" "$after"
}

catalog_negatives() {
    local args key
    clusters > "$tmp/clusters"
    check "missing $stump source catalog" "$tmp/clusters" \
        'any(.clusters[]; .id==$id and .layer_kind=="source-catalog")' --arg id "$stump"
    key=$(rest ask catalog '{"cluster":"source/stumpwm","pattern":{"subject":"group","predicate":"anchored-in"}}' |
        jq -er '.facts[0].object.literal | strings | select(length>0)')
    args=$(jq -nc --arg key "$key" --arg id "$stump" '{cluster:$id,source_ref:"W6 layer separation",
        source_anchor_keys:[$key], facts:[{subject:"group",predicate:"spike-plan",object:{literal:"prototype"}}]}')
    reject "$stump" catalog tell "$args" 422 forbidden-predicate
    reject "$stump" catalog tell "$(jq -c 'del(.source_anchor_keys) | .facts[0] += {predicate:"root",object:{literal:true}}' <<< "$args")" \
        422 missing-source-anchor
    reject "$stump" catalog tell "$(jq -c --arg target "$rev1#group" \
        '.facts[0] += {predicate:"structural-relations",object:{entity:$target}}' <<< "$args")" 422 cross-layer-reference
    tools_hidden catalog tell '["record_alignment","apply_derivation","reweight_synthesis_profile","diff_synthesis"]'
    printf 'PASS catalog tool visibility\n'
}

synth_negatives() {
    local phantom='source/gnu-emacs#major-mode-phantom' borrow freehand
    clusters > "$tmp/clusters"
    check "missing synthesis revisions $rev1 and $rev2" "$tmp/clusters" '
        any(.clusters[]; .id==$a and .layer_kind=="synthesis") and
        any(.clusters[]; .id==$b and .layer_kind=="synthesis" and .parent_revision==$a and
            (.imports | index("source/gnu-emacs")!=null))' --arg a "$rev1" --arg b "$rev2"
    snapshot source/gnu-emacs "$tmp/emacs"
    check "$phantom exists, cannot test a phantom borrow" "$tmp/emacs" \
        'all(.[]; .record!="entity" or .qid!=$q)' -s --arg q "$phantom"
    borrow=$(jq -nc --arg id "$rev2" --arg phantom "$phantom" '{synth_cluster:$id, operator:"borrow",
        source_entities:[$phantom],rationale:"Check rejection of an absent source entity.",
        target:{slug:"major-mode-phantom",canonical_name:"Phantom",meta_kind:"concept"}}')
    reject "$rev2" synthesize apply_derivation "$borrow" 422 phantom-import
    tools_hidden synthesize apply_derivation '["tell","define_type"]'
    printf 'PASS synthesis tool visibility\n'
    freehand=$(jq -nc --arg id "$rev2" '{cluster:$id,source_ref:"W6 layer separation",
        facts:[{subject:"buffer",predicate:"summary",object:{literal:"freehand noun"}}]}')
    reject "$rev2" general tell "$freehand" 422 freehand-target-noun
    # apply_derivation checks revision mutability before resolving the source.
    reject "$rev1" synthesize apply_derivation "$(jq -c --arg id "$rev1" '.synth_cluster=$id' <<< "$borrow")" \
        422 revision-immutable
}

diff_check() {
    local request data=$tmp/diff.json id
    snapshot "$design" "$tmp/design.before"
    request=$(jq -nc --arg a "$rev1" --arg b "$rev2" '{jsonrpc:"2.0",id:1,method:"tools/call",
        params:{name:"diff_synthesis",arguments:{rev_a:$a,rev_b:$b}}}')
    post 'mcp?mode=design' "$request" > "$tmp/diff.first"
    post 'mcp?mode=design' "$request" > "$tmp/diff.second"
    cmp -s "$tmp/diff.first" "$tmp/diff.second" || die 'diff responses differ at the byte level'
    snapshot "$design" "$tmp/design.after"
    cmp -s "$tmp/design.before" "$tmp/design.after" || die "$design snapshot changed during diff"
    jq -e 'select(.id==1 and .result.isError==false) | .result.structuredContent | objects' "$tmp/diff.first" > "$data" ||
        die "diff_synthesis failed: $(cat "$tmp/diff.first")"

    check 'unaccounted source entities' "$data" '.unaccounted.rev_a==0 and .unaccounted.rev_b==0'
    snapshot "$rev1" "$tmp/rev1"
    snapshot "$rev2" "$tmp/rev2"
    # The reweight creates rev2's profile during the fork. Cartulary's monotonic
    # UUIDv7 IDs let us check that the last design commit predates that fork
    # even when this verifier first runs after the reweight.
    check "$design must pin rev1 and predate the reweight" "$tmp/design.before" '
        def uuid7: type=="string" and test("^[0-9a-f]{8}-[0-9a-f]{4}-7[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$");
        first($rev2[] | select(.record=="synthesis-profile" and .synth_cluster==$b)) as $profile |
        any(.[]; .record=="cluster" and .id==$design and .layer_kind=="app-design" and .imports==[$a] and
            (.last_commit|uuid7) and ($profile.id|uuid7) and .last_commit < $profile.id)' \
        -s --slurpfile rev2 "$tmp/rev2" --arg a "$rev1" --arg b "$rev2" --arg design "$design"
    check 'no impacted design scenario realizes a StumpWM-derived rev1 target' "$data" '
        def live: .status as $s | ["active","disputed","human-verified"] | index($s)!=null;
        any(.impacted_design_entities[]; . as $row |
            .cluster==$design and .via=="realizes" and
            any($ds[]; .record=="entity" and .qid==$row.entity and .is_stub==false and
                (.meta_kind=="scenario" or .type=="scenario")) and
            any($ds[]; .record=="fact" and live and .subject==$row.entity and
                .predicate=="realizes" and .object.entity==$row.target) and
            any($synth[]; .record=="fact" and live and .subject==$row.target and .predicate=="derived-from" and
                (.object.entity | strings | startswith("source/stumpwm#"))))' \
        --arg design "$design" --slurpfile ds "$tmp/design.before" --slurpfile synth "$tmp/rev1"

    # Join every promotion (including any beyond the required four) against
    # rev2's actual imports and the current non-stub source entities.
    jq -sr --arg id "$rev2" '.[] | select(.record=="cluster" and .id==$id) | .imports[]' "$tmp/rev2" > "$tmp/imports"
    : > "$tmp/defined"
    while IFS= read -r id; do
        [[ $id =~ ^source/[a-z0-9.-]+$ ]] || die "unexpected source import $id"
        snapshot "$id" "$tmp/import"
        check "$id is not an imported source catalog" "$tmp/import" \
            'any(.[]; .record=="cluster" and .id==$id and .layer_kind=="source-catalog")' -s --arg id "$id"
        jq -c --arg id "$id" 'select(.record=="entity" and .cluster==$id and .is_stub==false) | .qid' \
            "$tmp/import" >> "$tmp/defined"
    done < "$tmp/imports"
    check 'promotion references an absent, stub or unimported entity' "$data" '
        all(.promoted[]; .source_entity as $q | if ($defined|index($q))!=null then true else error($q) end)' \
        --slurpfile defined "$tmp/defined"
    check 'unresolved dispatch-order conflict or open conflicts' "$data" '
        any(.conflicts.resolved[]; .family=="dispatch-order") and .conflicts.still_open==[]'
    check 'missing explicit StumpWM demotion' "$data" '
        [.demoted[] | select(.to_operator as $op | ["subsumed","defer","drop"] | index($op)!=null) | .source_entity] as $demoted |
        (["source/stumpwm#group","source/stumpwm#head","source/stumpwm#frame-preference"] - $demoted)==[]'
    check 'missing CLIM/Emacs promotion' "$data" '
        (["source/clim-2#sheet","source/clim-2#command-table","source/gnu-emacs#major-mode",
          "source/gnu-emacs#display-buffer-alist"] - [.promoted[].source_entity])==[]'
    check 'no unchanged invariants' "$data" '.invariants.unchanged_count | type=="number" and .>0'
    check 'unexpected StumpWM profile delta' "$data" '
        def near($x): type=="number" and ((.-$x)|fabs)<1e-9;
        .profile_delta["source/stumpwm"] | type=="array" and length==2 and (.[0]|near(0.33)) and (.[1]|near(0.10))'
    clusters > "$tmp/clusters"
    check 'both synthesis gates must be ready' "$tmp/clusters" '
        [.clusters[] | select(.layer_kind=="synthesis" and .gate_status=="ready") | .id] as $ready |
        ([$a,$b]-$ready)==[]' --arg a "$rev1" --arg b "$rev2"

    mkdir -p -- "$(dirname -- "$diff_out")"
    publish=$(mktemp -- "$diff_out.XXXXXXXX")
    cp -- "$data" "$publish"
    mv -T -- "$publish" "$diff_out"
    publish=
    printf 'PASS diff, all seven checks and identical wire bytes; saved %s\n' "$diff_out"
}

[[ $# == 1 ]] || die "usage: $0 {probes|negatives|negatives-synth|diff|all}"
case $1 in
    probes) probes ;;
    negatives)
        catalog_negatives
        clusters > "$tmp/clusters"
        has_rev2=$(jq -r --arg id "$rev2" 'any(.clusters[]; .id==$id)' "$tmp/clusters")
        if [[ $has_rev2 == true ]]; then synth_negatives; else printf 'SKIP synthesis negatives: %s absent\n' "$rev2"; fi ;;
    negatives-synth) synth_negatives ;;
    diff) diff_check ;;
    all) probes; catalog_negatives; synth_negatives; diff_check ;;
    *) die "unknown subcommand $1" ;;
esac
