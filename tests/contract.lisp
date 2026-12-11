(in-package #:cartulary.tests)

(fiveam:def-suite contract :in cartulary)
(fiveam:in-suite contract)

;;; Package locks

#+sbcl
(fiveam:test lisp-packages-locked-after-load
  (fiveam:is (sb-ext:package-locked-p :common-lisp)))

;;; Protocol lambda lists (ACTION_PLAN §2.1–2.3)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defparameter *expected-lambda-lists*
  '((backend-open (backend))
    (backend-close (backend))
    (backend-reset (backend))
    (list-cluster-records (backend &key layer))
    (load-cluster-snapshot (backend cluster-id &key include-justifications))
    (commit-changeset (backend changeset))
    (ensure-competency-pack (backend pack))
    (list-events (backend &key since cluster-id limit))
    (store-entity-vectors (backend cluster-id model rows))
    (load-entity-vectors (backend cluster-id model))
    (export-cluster (backend cluster-id format stream &key include-justifications status encoding
                     subgraph hops closed since-revision dedup-anchors justifications
                     profile mode tms scope))
    (replace-cluster-snapshot (backend cluster-id snapshot &key if-exists))
    (import-cluster (kb cluster-id snapshot &key if-exists format agent-id))
    (resolver-name (resolver))
    (index-cluster (resolver backend snapshot))
    (note-entities (resolver backend cluster-id entities))
    (drop-cluster-index (resolver cluster-id))
    (resolve-candidates (resolver cluster-id query &key aliases type-slug limit))
    (tell (kb cluster assertions &key agent-id source-ref source-anchor-keys confidence on-conflict entities expected-version))
    (untell (kb cluster fact-id &key agent-id reason expected-version))
    (mutate (kb cluster &key expected-version agent-id source-ref source-anchor-keys untells entities facts deletes on-conflict))
    (unjustify (kb cluster justification-id &key expected-version agent-id reason))
    (ask (kb cluster pattern &key include-inferred include-subtypes include-retracted include-tombstoned limit
          clauses include-imports include-proofs do-backward-rules))
    (ask-continuations (kb cluster goal continuation
                        &key include-inferred include-subtypes include-imports
                        do-backward-rules include-retracted include-tombstoned))
    (query (kb cluster &key clauses where select order-by limit offset count-only
            include-inferred include-subtypes include-imports include-proofs
            do-backward-rules include-tombstoned))
    (define-rule (kb cluster name &key direction importance body head enabled description
                  agent-id expected-version))
    (list-rules (kb cluster &key direction enabled-only))
    (undefine-rule (kb cluster name &key agent-id expected-version))
    (delete-entity (kb cluster qid &key expected-version on-references agent-id reason))
    (rename-entity (kb cluster old-slug new-slug &key expected-version agent-id))
    (update-type (kb cluster type-slug &key expected-version parent-type parent-types meta-kind
                  expected-predicates remove-predicates predicates preview agent-id))
    (list-all (kb cluster type-slug &key include-subtypes only-incomplete include-tombstoned))
    (explain (kb cluster fact-id))
    (get-gaps (kb cluster &key target kinds))
    (get-frontier (kb cluster))
    (derive-findings (kb cluster state))
    (rule-packs (cluster))
    (wire-form (object))))

(defun lambda-list-names (lambda-list)
  (mapcar (lambda (item) (symbol-name (if (consp item) (first item) item))) lambda-list))

(fiveam:test protocol-generic-lambda-lists
  (loop for (name expected) in *expected-lambda-lists*
        for symbol = (find-symbol (symbol-name name) :cartulary.core)
        do (fiveam:is (eq :external (nth-value 1 (find-symbol (symbol-name name) :cartulary.core)))
                      "~A is not exported from CARTULARY.CORE" name)
           (fiveam:is (typep (fdefinition symbol) 'generic-function) "~A is not generic" name)
           (fiveam:is (equal (lambda-list-names expected)
                             (lambda-list-names (sb-introspect:function-lambda-list (fdefinition symbol))))
                      "~A lambda list is ~S" name
                      (sb-introspect:function-lambda-list (fdefinition symbol)))))

(defclass probe-catalog-cluster (source-catalog-cluster) ())

(defmethod rule-packs append ((cluster probe-catalog-cluster))
  '(:probe))

(defmethod derive-findings append (kb (cluster probe-catalog-cluster) state)
  (declare (ignore kb state))
  (list :probe-finding))

(fiveam:test rule-packs-and-findings-append
  (let ((general (make-cluster-instance :layer-kind :general :id "historical-computing"))
        (probe (make-instance 'probe-catalog-cluster :id "source/probe")))
    (fiveam:is (equal '(:baseline :ontology-quality) (rule-packs general)))
    (fiveam:is (equal '(:baseline :catalog :ontology-quality :probe) (rule-packs probe)))
    (fiveam:is (equal '(:probe-finding) (derive-findings nil probe nil)))))

(fiveam:test contract-version
  (fiveam:is (string= "1.2.0" +contract-version+)))

;;; Identity & vocabulary

(fiveam:test uuid-v7-format-and-monotonicity
  (let ((ids (loop repeat 5000 collect (make-uuid-v7)))
        (now (unix-time-ms)))
    (fiveam:is (every #'uuid-v7-p ids))
    (fiveam:is (every #'valid-uuid-p ids))
    (fiveam:is (= 5000 (length (remove-duplicates ids :test #'string=))))
    (fiveam:is (loop for (a b) on ids while b always (string< a b)))
    (fiveam:is (<= (abs (- now (uuid-v7-unix-ms (car (last ids))))) 5000))
    (fiveam:is (char= #\7 (char (first ids) 14)))
    (fiveam:is (find (char (first ids) 19) "89ab"))))

(fiveam:test cluster-id-slug-qid-validation
  (dolist (id '("historical-computing" "source/herdr-core" "source/clim-2" "synth/common-mux@rev2" "books"))
    (fiveam:is (valid-cluster-id-p id) "~S should be a cluster id" id))
  (dolist (id '("" "Source/x" "a/b/c" "synth/x@rev0" "synth/x@rev" "x#y" "a b"))
    (fiveam:is (not (valid-cluster-id-p id)) "~S should not be a cluster id" id))
  (dolist (slug '("pdp-11" "*top-map*" "window-dedicated-p" "1+" "set-process-window-size" "terminal.attach" "a_b"))
    (fiveam:is (valid-slug-p slug) "~S should be a slug" slug))
  (dolist (slug (list "" "PDP-11" "a b" "a/b" "a#b" "<x>" "a%b" (make-string 129 :initial-element #\a)))
    (fiveam:is (not (valid-slug-p slug)) "~S should not be a slug" slug))
  (fiveam:is (valid-qid-p "source/clim-2#presentation"))
  (fiveam:is (valid-qid-p "synth/common-mux@rev2#buffer"))
  (fiveam:is (not (valid-qid-p "presentation")))
  (fiveam:is (not (valid-qid-p "source/clim-2#")))
  (fiveam:is (equal '("source/clim-2" "presentation")
                    (multiple-value-list (parse-qid "source/clim-2#presentation"))))
  (fiveam:is (string= "books#soul-of-a-new-machine" (make-qid "books" "soul-of-a-new-machine")))
  (fiveam:is (string= "books#x" (resolve-ref "x" "books")))
  (fiveam:is (string= "other#x" (resolve-ref "other#x" "books")))
  (fiveam:is (= 2 (cluster-id-revision "synth/common-mux@rev2")))
  (fiveam:is (null (cluster-id-revision "synth/common-mux")))
  (fiveam:is (string= "synth/common-mux@rev3" (cluster-id-at-revision "synth/common-mux@rev2" 3)))
  (signals-validation ("qid") (check-qid "nope"))
  (signals-validation ("cluster") (check-cluster-id "Nope"))
  (signals-validation ("slug") (make-qid "books" "Bad Slug")))

(fiveam:test closed-vocabularies
  (fiveam:is (eq :source-catalog (parse-vocab 'layer-kind "source-catalog")))
  (fiveam:is (eq :bridge-new (parse-vocab 'derivation-operator "bridge-new")))
  (fiveam:is (eq :human-verified (parse-vocab 'fact-status "human-verified")))
  (fiveam:is (equal '("general" "source-catalog" "synthesis" "app-design") (vocabulary-strings 'layer-kind)))
  (fiveam:is (= 9 (length +derivation-operators+)))
  (fiveam:is (= 25 (length +finding-kinds+)))
  (fiveam:is (eq :absence-contradiction (parse-vocab 'finding-kind "absence-contradiction")))
  (fiveam:is (eq :dangling-disposition-target (parse-vocab 'finding-kind "dangling-disposition-target")))
  (fiveam:is (eq :overly-specific-predicate (parse-vocab 'finding-kind "overly-specific-predicate")))
  (fiveam:is (eq :dangling-inverse-predicate (parse-vocab 'finding-kind "dangling-inverse-predicate")))
  (fiveam:is (eq :non-bijective-inverse-predicate (parse-vocab 'finding-kind "non-bijective-inverse-predicate")))
  (fiveam:is (eq :polymorphic-literal-predicate (parse-vocab 'finding-kind "polymorphic-literal-predicate")))
  (fiveam:is (eq :undeclared-predicate (parse-vocab 'finding-kind "undeclared-predicate")))
  (fiveam:is (= 7 (length +invariant-families+)))
  (fiveam:is (null (find-symbol "ZZ-NOT-A-LAYER" :keyword)))
  (signals-validation ("layer_kind") (parse-vocab 'layer-kind "zz-not-a-layer"))
  (signals-validation () (parse-vocab 'layer-kind "SOURCE-CATALOG"))
  (signals-validation () (parse-vocab 'layer-kind 42))
  (fiveam:is (null (find-symbol "ZZ-NOT-A-LAYER" :keyword)))
  (fiveam:is (eq :ready (check-vocab 'gate-status :ready)))
  (signals-validation () (check-vocab 'gate-status :general)))

(fiveam:test normalize-term-and-slugify
  (fiveam:is (string= (normalize-term "PDP-11") (normalize-term "pdp 11")))
  (fiveam:is (string= "pdp11" (normalize-term "PDP-11")))
  (fiveam:is (string= "pdp11" (normalize-term "ＰＤＰ－１１")))
  (fiveam:is (string= "vax11780" (normalize-term "VAX-11/780")))
  (fiveam:is (string= (normalize-term "terminal.attach") (normalize-term "Terminal Attach")))
  (fiveam:is (string= "*top-map*" (slugify "*TOP-MAP*")))
  (fiveam:is (string= "frame-tree-leaf" (slugify "  Frame Tree / Leaf  ")))
  (fiveam:is (string= "retry-geometry" (slugify "RETRY-GEOMETRY")))
  (fiveam:is (valid-slug-p (slugify (make-string 300 :initial-element #\x))))
  (signals-validation () (slugify "///")))

;;; Model, changeset, snapshot export

(defun sample-snapshot (&key reverse)
  (let* ((cluster-id "source/herdr-core")
         (cluster (make-cluster-instance :layer-kind :source-catalog :id cluster-id
                                         :description "Herdr core" :prefix "hc" :version 7
                                         :gate-status :draft :created-at "2026-12-06T00:00:00.000Z"))
         (terminal (make-entity :cluster-id cluster-id :slug "terminal" :canonical-name "Terminal"
                                :aliases '("hc terminal") :meta-kind :concept :type-slug "concept"))
         (attach (make-entity :cluster-id cluster-id :slug "terminal.attach" :meta-kind :operation))
         (stub (make-entity :cluster-id cluster-id :slug "channel" :stub-p t))
         (fact-a (make-instance 'fact :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef80" :cluster-id cluster-id
                                      :subject (entity-qid attach) :predicate "mutates"
                                      :object (make-entity-object (entity-qid terminal))
                                      :anchor-ids '("01a24a3d-4a32-7352-b1d4-cc5c71d9ef81")
                                      :asserted-by "cat-hc" :source-ref "hc-schema:0.1.22"))
         (fact-b (make-instance 'fact :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef82" :cluster-id cluster-id
                                      :subject (entity-qid terminal) :predicate "identity-basis"
                                      :object (make-literal-object "terminal id string" :string)
                                      :confidence 0.75d0 :status :disputed))
         (justification (make-instance 'justification :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef83"
                                                      :fact-id (fact-id fact-a) :support :source
                                                      :detail (json-object "anchor" "rpc:terminal.attach")))
         (card (make-instance 'schema-card :cluster-id cluster-id :type-slug "concept"
                                           :meta-kind :concept
                                           :expected-predicates '("supertype" "identity-basis")))
         (predicate (make-instance 'predicate-def :cluster-id cluster-id :slug "identity-basis"
                                                  :cardinality :single :value-kind :literal))
         (anchor (make-instance 'source-anchor :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef81"
                                               :cluster-id cluster-id :anchor-key "rpc:terminal.attach"
                                               :kind :cli-schema :locator "hc-schema:0.1.22#/methods/13"
                                               :coverage-status :cataloged))
         (cq (make-instance 'cq-resolution :cluster-id cluster-id :cq-code "CQ-PROCESS-GEOMETRY"
                                           :status :answered :supporting-fact-ids (list (fact-id fact-a))))
         (alignment (make-instance 'alignment :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef84"
                                              :synth-cluster-id "synth/common-mux@rev1"
                                              :left-qid "source/clim-2#application-frame"
                                              :right-qid "source/gnu-emacs#frame"
                                              :alignment-rel :partial-analog))
         (profile (make-instance 'synthesis-profile :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef85"
                                                    :synth-cluster-id "synth/common-mux@rev1"
                                                    :profile-name "balanced"
                                                    :source-weights '(("source/clim-2" . 0.34d0)
                                                                      ("source/herdr-core"))))
         (derivation (make-instance 'derivation :id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef86"
                                                :lineage-id "01a24a3d-4a32-7352-b1d4-cc5c71d9ef86"
                                                :synth-cluster-id "synth/common-mux@rev1"
                                                :profile-id (synthesis-profile-id profile)
                                                :operator :defer :until "multi-monitor"
                                                :source-qids '("source/stumpwm#head")
                                                :rationale "Single-head first.")))
    (flet ((order (list) (if reverse (reverse list) list)))
      (make-cluster-snapshot :cluster cluster
                             :entities (order (list terminal attach stub))
                             :facts (order (list fact-a fact-b))
                             :justifications (list justification)
                             :schema-cards (list card)
                             :predicate-defs (list predicate)
                             :anchors (list anchor)
                             :cq-resolutions (list cq)
                             :alignments (list alignment)
                             :profiles (list profile)
                             :derivations (list derivation)))))

(fiveam:test cluster-instances-by-layer
  (loop for (layer class) in '((:general general-cluster) (:source-catalog source-catalog-cluster)
                               (:synthesis synthesis-cluster) (:app-design app-design-cluster))
        for cluster = (make-cluster-instance :layer-kind layer :id "x")
        do (fiveam:is (typep cluster class))
           (fiveam:is (eq layer (cluster-layer-kind cluster))))
  (signals-validation ("layer_kind") (make-cluster-instance :layer-kind :nope :id "x"))
  (signals-validation ("gate_status") (make-cluster-instance :layer-kind :general :id "x" :gate-status :nope)))

(fiveam:test record-validation
  (signals-validation ("qid") (make-instance 'entity :qid "x#a" :cluster-id "x" :slug "b"))
  (signals-validation ("cluster") (make-entity :cluster-id "Bad" :slug "a"))
  (signals-validation ("object")
    (make-instance 'fact :id (make-uuid-v7) :cluster-id "x" :subject "x#a" :predicate "p" :object '(:entity "nope")))
  (signals-validation ("confidence")
    (make-instance 'fact :id (make-uuid-v7) :cluster-id "x" :subject "x#a" :predicate "p"
                         :object (make-literal-object 1) :confidence 2))
  (signals-validation ("lineage_id")
    (make-instance 'derivation :id (make-uuid-v7) :synth-cluster-id "s@rev1" :profile-id (make-uuid-v7)
                               :operator :borrow :rationale "r"))
  (fiveam:is (string= "x#a" (entity-qid (make-entity :cluster-id "x" :slug "a"))))
  (let ((absent (make-absent-object)))
    (fiveam:is (absent-object-p absent))
    (fiveam:is (object-ref-p absent))
    (fiveam:is (not (entity-object-p absent)))
    (fiveam:is (not (literal-object-p absent)))
    (fiveam:is (null (object-qid absent)))
    (fiveam:is (null (object-literal-value absent)))
    (fiveam:is (null (object-literal-datatype absent)))
    (fiveam:is (not (object-ref-p '(:absent t))))
    (fiveam:is (string= "{\"absent\":true}" (json-string (encode-field-value :object-ref absent))))
    (fiveam:is (equal absent (decode-field-value :object-ref (j "{'absent':true}") "object")))
    (signals-validation ("object") (decode-field-value :object-ref (j "{'absent':false}") "object"))
    (signals-validation ("object") (decode-field-value :object-ref (j "{'absent':true,'entity':'x#a'}") "object"))
    (signals-validation ("object") (decode-field-value :object-ref (j "{'absent':true,'literal':1}") "object"))
    (let* ((cluster (make-cluster-instance :layer-kind :general :id "x" :version 1))
           (ent (make-entity :cluster-id "x" :slug "a"))
           (fact (make-instance 'fact :id (make-uuid-v7) :cluster-id "x" :subject "x#a"
                                      :predicate "resistant-to" :object absent))
           (snap (make-cluster-snapshot :cluster cluster :entities (list ent) :facts (list fact)))
           (jsonl (snapshot->jsonl-string snap))
           (reread (jsonl->snapshot jsonl))
           (trig (with-output-to-string (out) (snapshot->trig snap out))))
      (fiveam:is (string= (json-string (wire-form fact)) (json-string fact)))
      (fiveam:is (absent-object-p (fact-object (first (snapshot-facts reread)))))
      (fiveam:is (string= jsonl (snapshot->jsonl-string reread)))
      (fiveam:is (search "<urn:cartulary:v:absent>" trig)))))

(fiveam:test changeset-closed-operations
  (let ((changeset (make-changeset :cluster-id "x" :expected-version 3 :agent-id "a"))
        (entity (make-entity :cluster-id "x" :slug "a")))
    (fiveam:is (changeset-empty-p changeset))
    (fiveam:is (uuid-v7-p (changeset-commit-id changeset)))
    (changeset-insert changeset entity)
    (changeset-upsert changeset (make-instance 'predicate-def :cluster-id "x" :slug "p"))
    (changeset-update changeset :fact-status :fact-id (make-uuid-v7) :status :retracted
                                             :retracted-at (now-timestamp))
    (changeset-update changeset :cluster-gate :cluster-id "x" :gate-status :ready)
    (fiveam:is (equal (list entity) (changeset-inserts changeset)))
    (fiveam:is (= 1 (length (changeset-upserts changeset))))
    (fiveam:is (equal '(:fact-status :cluster-gate) (mapcar #'first (changeset-updates changeset))))
    (fiveam:is (not (changeset-empty-p changeset)))
    (signals-validation () (changeset-insert changeset (make-instance 'schema-card :cluster-id "x" :type-slug "t")))
    (signals-validation () (changeset-upsert changeset entity))
    (signals-validation () (changeset-update changeset :rename-cluster :cluster-id "x"))
    (signals-validation () (changeset-update changeset :fact-status :fact-id (make-uuid-v7)))
    (signals-validation () (changeset-update changeset :fact-status :fact-id (make-uuid-v7) :status :ready))
    (signals-validation () (changeset-update changeset :cluster-gate :cluster-id "x" :gate-status :ready :extra 1)))
  (signals-validation () (make-changeset :cluster-id "x" :expected-version 0))
  (fiveam:is (typep (make-changeset :cluster-id "x" :expected-version 0
                                    :cluster-record (make-cluster-instance :layer-kind :general :id "x"))
                    'changeset)))

(fiveam:test snapshot-jsonl-round-trip-determinism
  (let* ((export (snapshot->jsonl-string (sample-snapshot)))
         (lines (remove "" (uiop:split-string export :separator '(#\Newline)) :test #'string=))
         (reread (jsonl->snapshot export)))
    (fiveam:is (string= export (snapshot->jsonl-string reread)))
    (fiveam:is (string= export (snapshot->jsonl-string (sample-snapshot :reverse t))))
    (fiveam:is (string= export (with-output-to-string (out) (write-snapshot :jsonl (sample-snapshot) out))))
    (fiveam:is (= 14 (length lines)))
    (fiveam:is (equal '("cluster" "entity" "fact" "justification" "schema-card" "predicate-def"
                        "source-anchor" "cq-resolution" "alignment" "synthesis-profile" "derivation")
                      (remove-duplicates (mapcar (lambda (line) (gethash "record" (parse-json line))) lines)
                                         :test #'string= :from-end t)))
    (fiveam:is (equal '("source/herdr-core#channel" "source/herdr-core#terminal" "source/herdr-core#terminal.attach")
                      (mapcar #'entity-qid (snapshot-entities reread))))
    (dolist (line lines)
      (fiveam:is (string= line (json-string (parse-json line))) "Line is not canonical: ~A" line))
    (fiveam:is (eq :source-catalog (cluster-layer-kind (snapshot-cluster reread))))
    (fiveam:is (= 7 (snapshot-version reread)))
    (fiveam:is (equal '(("source/clim-2" . 0.34d0) ("source/herdr-core"))
                      (synthesis-profile-source-weights (first (snapshot-profiles reread)))))
    (fiveam:is (eq :string (object-literal-datatype
                            (fact-object (find "identity-basis" (snapshot-facts reread)
                                               :key #'fact-predicate :test #'string=)))))
    (signals-validation ("surprise")
      (jsonl->snapshot (substitute #\" #\' (format nil "{'record':'cluster','id':'x','layer_kind':'general','gate_status':'draft','version':1}~%{'record':'entity','qid':'x#a','cluster':'x','slug':'a','meta_kind':'general','surprise':1}~%"))))))

(fiveam:test snapshot-jsonl-without-justifications-and-record-json-parity
  (let* ((snap (sample-snapshot))
         (full (snapshot->jsonl-string snap))
         (trimmed (snapshot->jsonl-string snap :include-justifications nil))
         (trimmed-lines (remove "" (uiop:split-string trimmed :separator '(#\Newline)) :test #'string=))
         (reread (jsonl->snapshot trimmed)))
    (fiveam:is (= 1 (length (snapshot-justifications snap))))
    (fiveam:is (null (snapshot-justifications reread)))
    (fiveam:is (= 13 (length trimmed-lines)))
    (fiveam:is (not (member "justification"
                            (mapcar (lambda (line) (gethash "record" (parse-json line))) trimmed-lines)
                            :test #'string=)))
    (fiveam:is (string= trimmed (with-output-to-string (out)
                                  (write-snapshot :jsonl snap out :include-justifications nil))))
    (fiveam:is (string= full (snapshot->jsonl-string snap :include-justifications t)))
    (dolist (record (cons (snapshot-cluster snap) (snapshot-records snap)))
      (fiveam:is (string= (json-string (wire-form record)) (json-string record))
                 "Direct record streaming must match wire-form for ~A" (record-wire-name record)))))

;;; Conditions

(fiveam:test condition-hierarchy-codes-and-statuses
  (loop for (class parent code status) in
        '((validation-error cartulary-error -32602 400)
          (duplicate-entity validation-error -32602 400)
          (cluster-not-found not-found -32004 404)
          (entity-not-found not-found -32004 404)
          (fact-not-found not-found -32004 404)
          (missing-source-anchor layer-boundary-violation -32010 422)
          (forbidden-predicate layer-boundary-violation -32010 422)
          (cross-layer-reference layer-boundary-violation -32010 422)
          (phantom-import layer-boundary-violation -32010 422)
          (freehand-target-noun layer-boundary-violation -32010 422)
          (untraceable-design-entity layer-boundary-violation -32010 422)
          (single-valued-conflict cartulary-error -32011 409)
          (gate-not-ready cartulary-error -32012 409)
          (stale-cluster-version cartulary-error -32013 409)
          (revision-immutable cartulary-error -32014 409)
          (uniqueness-violation cartulary-error -32015 409)
          (entity-referenced cartulary-error -32016 409)
          (backend-error cartulary-error -32603 503))
        for condition = (make-condition class)
        do (fiveam:is (typep condition parent) "~A is not a ~A" class parent)
           (fiveam:is (typep condition 'error))
           (fiveam:is (= code (condition-json-rpc-code condition)) "~A code" class)
           (fiveam:is (= status (condition-rest-status condition)) "~A status" class))
  (let ((condition (make-condition 'phantom-import :cluster-id "synth/common-mux@rev2"
                                                   :offending "source/gnu-emacs#major-mode-phantom"
                                                   :message "not cataloged")))
    (fiveam:is (string= "phantom-import" (layer-boundary-violation-rule condition)))
    (let ((wire (parse-json (json-string (wire-form condition)))))
      (fiveam:is (= -32010 (gethash "code" wire)))
      (fiveam:is (string= "phantom-import" (gethash "condition" wire)))
      (fiveam:is (string= "source/gnu-emacs#major-mode-phantom"
                          (gethash "offending" (gethash "data" wire))))))
  (fiveam:is (string= "cluster" (not-found-kind (make-condition 'cluster-not-found :id "x"))))
  (fiveam:is (equal '(:kind "fact" :id "f") (condition-data (make-condition 'fact-not-found :id "f")))))

;;; Union resolver

(defclass fixed-resolver (entity-resolver)
  ((candidates :initarg :candidates :reader fixed-candidates)
   (degraded :initarg :degraded :initform nil :reader fixed-degraded)))

(defmethod resolve-candidates ((resolver fixed-resolver) cluster-id query &key aliases type-slug limit)
  (declare (ignore cluster-id query aliases type-slug limit))
  (values (fixed-candidates resolver) (fixed-degraded resolver)))

(defun candidate* (qid score kind)
  (make-instance 'candidate :qid qid :score score :match-kind kind))

(fiveam:test union-resolver-merges-by-max-score
  (let* ((lexical (make-instance 'fixed-resolver
                                 :candidates (list (candidate* "h#pdp-11" 0.9 :trigram)
                                                   (candidate* "h#pdp-10" 0.6 :trigram))))
         (embedding (make-instance 'fixed-resolver :degraded t
                                   :candidates (list (candidate* "h#pdp-10" 0.7 :embedding)
                                                     (candidate* "h#dec" 0.4 :embedding))))
         (union (make-union-resolver lexical embedding)))
    (fiveam:is (string= "union" (resolver-name union)))
    (multiple-value-bind (candidates degraded) (resolve-candidates union "h" "PDP 11" :limit 2)
      (fiveam:is-true degraded)
      (fiveam:is (equal '("h#pdp-11" "h#pdp-10") (mapcar #'candidate-qid candidates)))
      (fiveam:is (eq :embedding (candidate-match-kind (second candidates)))))))

;;; Tool schemas (ACTION_PLAN §2.4)

(defparameter *expected-tools*
  '("list_clusters" "create_cluster" "resolve_entity" "define_type" "tell" "untell" "mutate" "unjustify"
    "ask" "query" "list_all" "get_frontier" "get_gaps" "explain" "get_review_feed" "import_cluster"
    "define_rule" "list_rules" "undefine_rule"
    "delete_entity" "rename_entity" "update_type"
    "seed_source_anchors" "catalog_entity" "mark_anchor_out_of_scope" "resolve_competency_question"
    "check_catalog_gate"
    "record_alignment" "apply_derivation" "reweight_synthesis_profile" "diff_synthesis"
    "suggest_merge"))

(defparameter *expected-mode-matrix*
  '((:general "list_clusters" "create_cluster" "resolve_entity" "define_type" "tell" "untell" "mutate"
     "unjustify" "ask" "query" "list_all" "get_frontier" "get_gaps" "explain" "get_review_feed"
     "import_cluster" "define_rule" "list_rules" "undefine_rule"
     "delete_entity" "rename_entity" "update_type"
     "seed_source_anchors" "mark_anchor_out_of_scope")
    (:catalog "list_clusters" "create_cluster" "resolve_entity" "define_type" "tell" "untell" "mutate"
     "ask" "list_all" "get_frontier" "get_gaps" "explain"
     "seed_source_anchors" "catalog_entity" "mark_anchor_out_of_scope" "resolve_competency_question"
     "check_catalog_gate")
    (:synthesize "list_clusters" "create_cluster" "resolve_entity" "untell" "ask" "list_all"
     "get_frontier" "get_gaps" "explain"
     "record_alignment" "apply_derivation" "reweight_synthesis_profile" "diff_synthesis" "suggest_merge")
    (:design "list_clusters" "create_cluster" "resolve_entity" "define_type" "tell" "untell" "mutate"
     "ask" "list_all" "get_gaps" "explain" "diff_synthesis" "suggest_merge")))

(defun schema-structure-errors (schema root path)
  "Structural check of SCHEMA against the JSON Schema 2020-12 keywords Cartulary uses."
  (let ((errors '()))
    (labels ((fail (control &rest arguments)
               (push (format nil "~A: ~?" path control arguments) errors))
             (sub (subschema suffix)
               (setf errors (append (schema-structure-errors subschema root (format nil "~A/~A" path suffix))
                                    errors)))
             (sub-array (value key)
               (if (and (json-array-p value) (plusp (length value)))
                   (loop for subschema across value for i from 0 do (sub subschema (format nil "~A/~D" key i)))
                   (fail "~A must be a non-empty array" key)))
             (non-negative-integer (key value)
               (unless (and (integerp value) (>= value 0)) (fail "~A must be a non-negative integer" key))))
      (cond
        ((member schema '(t nil)))
        ((not (hash-table-p schema)) (fail "schema is not an object or boolean"))
        (t
         (maphash
          (lambda (key value)
            (cond
              ((not (member key *schema-keywords* :test #'string=)) (fail "unknown keyword ~S" key))
              ((string= key "$schema")
               (unless (and (eq schema root) (equal value "https://json-schema.org/draft/2020-12/schema"))
                 (fail "$schema must be the 2020-12 dialect at the root")))
              ((string= key "$defs")
               (if (hash-table-p value)
                   (maphash (lambda (name subschema) (sub subschema (format nil "$defs/~A" name))) value)
                   (fail "$defs must be an object")))
              ((string= key "$ref")
               (let ((name (and (stringp value) (> (length value) 8) (string= "#/$defs/" value :end2 8)
                                (subseq value 8))))
                 (unless (and name (gethash "$defs" root) (nth-value 1 (gethash name (gethash "$defs" root))))
                   (fail "unresolvable $ref ~S" value))))
              ((string= key "type")
               (unless (if (json-array-p value)
                           (every (lambda (type) (member type *json-types* :test #'equal)) value)
                           (member value *json-types* :test #'equal))
                 (fail "bad type ~S" value)))
              ((string= key "enum")
               (unless (and (json-array-p value) (plusp (length value))) (fail "enum must be a non-empty array")))
              ((string= key "pattern")
               (handler-case (ppcre:create-scanner value)
                 (error () (fail "pattern ~S does not compile" value))))
              ((member key '("minLength" "minItems" "maxItems") :test #'string=) (non-negative-integer key value))
              ((member key '("minimum" "maximum") :test #'string=)
               (unless (realp value) (fail "~A must be a number" key)))
              ((member key '("format" "description") :test #'string=)
               (unless (stringp value) (fail "~A must be a string" key)))
              ((string= key "properties")
               (if (hash-table-p value)
                   (maphash (lambda (name subschema) (sub subschema (format nil "properties/~A" name))) value)
                   (fail "properties must be an object")))
              ((string= key "required")
               (unless (and (json-array-p value) (every #'stringp value)
                            (= (length value) (length (remove-duplicates value :test #'string=))))
                 (fail "required must be an array of unique strings"))
               (alexandria:when-let ((properties (and (equal (gethash "type" schema) "object")
                                                      (gethash "properties" schema))))
                 (loop for name across value
                       unless (nth-value 1 (gethash name properties))
                         do (fail "required ~S is not a property" name))))
              ((member key '("additionalProperties" "propertyNames" "items" "contains" "not" "if" "then" "else")
                       :test #'string=)
               (sub value key))
              ((string= key "prefixItems") (sub-array value key))
              ((member key '("anyOf" "oneOf" "allOf") :test #'string=) (sub-array value key))))
          schema)
         (when (equal (gethash "type" schema) "object")
           (multiple-value-bind (additional present) (gethash "additionalProperties" schema)
             (cond ((not present) (fail "object schema without explicit additionalProperties"))
                   ((and (gethash "properties" schema) additional)
                    (fail "object schema with properties must set additionalProperties:false"))))))))
    errors))

(fiveam:test twenty-two-tools-in-table-order
  (fiveam:is (equal *expected-tools* (gw::all-tool-names)))
  (fiveam:is (= 32 (length (gw::all-tool-names)))))

(fiveam:test mode-visibility-matrix
  (loop for (mode . names) in *expected-mode-matrix*
        do (fiveam:is (equal names (gw::tool-names-for-mode mode)) "~A mode: ~S" mode (gw::tool-names-for-mode mode))
           (fiveam:is (equal names (map 'list (lambda (d) (gethash "name" d))
                                        (gethash "tools" (gw::tools-list-result mode))))))
  (fiveam:is (gw::find-tool "tell" :catalog))
  (fiveam:is (gw::find-tool "define_type" :design) "design clusters define scenario types without ?mode=general")
  (fiveam:is (null (gw::find-tool "define_type" :synthesize)))
  (fiveam:is (gw::find-tool "suggest_merge" :design))
  (fiveam:is (null (gw::find-tool "suggest_merge" :catalog)))
  (fiveam:is (null (gw::find-tool "suggest_merge" :general)))
  (fiveam:is (null (gw::write-tool-p "suggest_merge")) "suggest_merge is read-only")
  (fiveam:is (null (gw::find-tool "tell" :synthesize)))
  (fiveam:is (null (gw::find-tool "apply_derivation" :catalog)))
  (fiveam:is (null (gw::find-tool "nonexistent"))))

(fiveam:test create-cluster-layer-narrowed-per-mode
  (loop for (mode layer) in '((:general "general") (:catalog "source-catalog")
                              (:synthesize "synthesis") (:design "app-design"))
        for enum = (gethash "enum" (gethash "layer_kind" (gethash "properties" (gw::tool-input-schema (tool "create_cluster") mode))))
        do (fiveam:is (equalp (vector layer) enum) "~A: ~S" mode enum))
  (fiveam:is (input-valid-p "create_cluster" "{'id':'source/clim-2','description':'CLIM II','layer_kind':'source-catalog','prefix':'clim','cq_packs':['ui-multiplexer-core']}" :catalog))
  (fiveam:is (not (input-valid-p "create_cluster" "{'id':'books','description':'Books','layer_kind':'general'}" :catalog)))
  (fiveam:is (input-valid-p "create_cluster" "{'id':'synth/common-mux','description':'mux','layer_kind':'synthesis','imports':['source/clim-2'],'profile':{'name':'balanced','source_weights':{'source/clim-2':0.34,'source/herdr-core':null}}}" :synthesize)))

(fiveam:test all-schemas-are-well-formed-2020-12
  (dolist (tool (gw::all-tools))
    (dolist (mode (cons nil +tool-modes+))
      (let ((input (gw::tool-input-schema tool mode)))
        (fiveam:is (null (schema-structure-errors input input "input"))
                   "~A input: ~S" (gw::tool-name tool) (schema-structure-errors input input "input"))
        (fiveam:is (equal "object" (gethash "type" input)))))
    (let ((output (gw::tool-output-schema tool)))
      (fiveam:is (null (schema-structure-errors output output "output"))
                 "~A output: ~S" (gw::tool-name tool) (schema-structure-errors output output "output"))
      (fiveam:is (equal "object" (gethash "type" output))))
    (dolist (mode (gw::tool-modes tool))
      (let* ((descriptor (gw::tool-descriptor tool mode))
             (text (json-string descriptor)))
        (fiveam:is (string= text (json-string (parse-json text))) "~A does not round-trip" (gw::tool-name tool))
        (fiveam:is (equal '("description" "inputSchema" "name" "outputSchema")
                          (sort (alexandria:hash-table-keys descriptor) #'string<)))))))

(fiveam:test tool-input-schemas-accept-and-reject
  (fiveam:is (input-valid-p "tell" "{'cluster':'historical-computing','source_ref':'wikipedia','facts':[{'subject':'pdp-11','predicate':'made-by','object':{'entity':'dec'}},{'subject':'pdp-11','predicate':'release-year','object':{'literal':1970,'datatype':'integer'}},{'subject':'pdp-11','predicate':'resistant-to','object':{'absent':true}}]}"))
  (fiveam:is (not (input-valid-p "tell" "{'cluster':'historical-computing','source_ref':'x','facts':[{'subject':'a','predicate':'b','object':{'absent':false}}]}")))
  (fiveam:is (not (input-valid-p "tell" "{'cluster':'historical-computing','source_ref':'x','facts':[{'subject':'a','predicate':'b','object':{'absent':true,'entity':'c'}}]}")))
  (fiveam:is (input-valid-p "ask" "{'cluster':'historical-computing','pattern':{'object':{'absent':true}}}"))
  (fiveam:is (not (input-valid-p "ask" "{'cluster':'historical-computing','pattern':{'object':{'absent':false}}}")))
  (fiveam:is (not (input-valid-p "tell" "{'cluster':'historical-computing','facts':[{'subject':'pdp-11','predicate':'made-by','object':{'entity':'dec'}}]}")))
  (fiveam:is (not (input-valid-p "tell" "{'cluster':'historical-computing','source_ref':'x','facts':[]}")))
  (fiveam:is (not (input-valid-p "tell" "{'cluster':'historical-computing','source_ref':'x','facts':[{'subject':'a','predicate':'b','object':{'entity':'c','literal':1}}]}")))
  (fiveam:is (not (input-valid-p "tell" "{'cluster':'historical-computing','source_ref':'x','agent':'me','facts':[{'subject':'a','predicate':'b','object':{'entity':'c'}}]}")))
  (fiveam:is (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev1','operator':'borrow','source_entities':['source/clim-2#presentation'],'rationale':'core','target':{'slug':'presentation','meta_kind':'concept','canonical_name':'Presentation'}}"))
  (fiveam:is (not (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev1','operator':'borrow','source_entities':['source/clim-2#presentation'],'rationale':'core'}")))
  (fiveam:is (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'merge','source_entities':['source/clim-2#command-table','source/gnu-emacs#major-mode'],'rationale':'one dispatch chain','target':{'slug':'command-table','meta_kind':'concept','canonical_name':'Command table'},'added_invariants':[{'slug':'inv-dispatch-order','statement':'prefix then mode then frame','invariant_family':'dispatch-order','applies_to':['command-table'],'resolves':['source/clim-2#inv-a','source/gnu-emacs#inv-b']}]}"))
  (fiveam:is (not (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'merge','source_entities':['source/clim-2#command-table','source/gnu-emacs#major-mode'],'rationale':'r','target':{'slug':'command-table','meta_kind':'concept','canonical_name':'Command table'},'added_invariants':[{'slug':'i','statement':'s','invariant_family':'dispatch-order','applies_to':['command-table']}]}")))
  (fiveam:is (not (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'merge','source_entities':['source/clim-2#command-table'],'rationale':'r','target':{'slug':'c','meta_kind':'concept','canonical_name':'C'},'added_invariants':[{'slug':'i','statement':'s','invariant_family':'dispatch-order','applies_to':['c'],'resolves':['a#b','a#c']}]}")))
  (fiveam:is (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'defer','source_entities':['source/stumpwm#head'],'rationale':'later','until':'multi-monitor'}"))
  (fiveam:is (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'drop','source_entities':['source/stumpwm#x11-window-reparenting'],'rationale':'r','reason':'wrong-paradigm'}"))
  (fiveam:is (not (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'drop','source_entities':['source/stumpwm#x'],'rationale':'r','reason':'because'}")))
  (fiveam:is (not (input-valid-p "apply_derivation" "{'synth_cluster':'synth/common-mux@rev2','operator':'adapt','source_entities':['source/gnu-emacs#buffer'],'rationale':'r','target':{'slug':'buffer','meta_kind':'concept','canonical_name':'Buffer'}}")))
  (fiveam:is (input-valid-p "resolve_competency_question" "{'cluster':'source/herdr-core','cq_code':'CQ-SPACE','supporting_fact_ids':['01a24a3d-4a32-7352-b1d4-cc5c71d9ef80']}"))
  (fiveam:is (input-valid-p "resolve_competency_question" "{'cluster':'source/herdr-core','cq_code':'CQ-SPACE','not_supported_rationale':'no geometry','source_anchor_keys':['rpc:terminal.get']}"))
  (fiveam:is (not (input-valid-p "resolve_competency_question" "{'cluster':'source/herdr-core','cq_code':'CQ-SPACE'}")))
  (fiveam:is (not (input-valid-p "resolve_competency_question" "{'cluster':'source/herdr-core','cq_code':'CQ-SPACE','not_supported_rationale':'no geometry'}")))
  (fiveam:is (not (input-valid-p "resolve_competency_question" "{'cluster':'source/herdr-core','cq_code':'CQ-SPACE','supporting_fact_ids':['01a24a3d-4a32-7352-b1d4-cc5c71d9ef80'],'not_supported_rationale':'x','source_anchor_keys':['k']}")))
  (fiveam:is (input-valid-p "catalog_entity" "{'cluster':'source/herdr-core','meta_kind':'operation','slug':'terminal.attach','facets':{'typed-input':['terminal','caller'],'mutates':'terminal','failure-or-edge-case':'not_found'},'source_anchor_keys':['rpc:terminal.attach']}"))
  (fiveam:is (not (input-valid-p "catalog_entity" "{'cluster':'source/herdr-core','meta_kind':'scenario','slug':'x','facets':{},'source_anchor_keys':['k']}")))
  (fiveam:is (not (input-valid-p "catalog_entity" "{'cluster':'source/herdr-core','meta_kind':'concept','slug':'x','facets':{'Bad Key':1},'source_anchor_keys':['k']}")))
  (fiveam:is (not (input-valid-p "mark_anchor_out_of_scope" "{'cluster':'source/x','anchor_keys':['k'],'rationale':'too short'}")))
  (fiveam:is (input-valid-p "ask" "{'cluster':'historical-computing','pattern':{'subject_type':'computer'}}"))
  (fiveam:is (input-valid-p "list_clusters" "{}")))

(fiveam:test wire-forms-satisfy-output-schemas
  (let* ((snapshot (sample-snapshot))
         (finding (make-instance 'finding :kind :frontier-stub :cluster-id "source/herdr-core"
                                          :subjects '("source/herdr-core#channel")
                                          :detail (json-object "referenced_by" (vector "x"))))
         (event (make-instance 'event :id (make-uuid-v7) :cluster-id "source/herdr-core" :kind :tell
                                      :actor "cat-hc" :created-at (now-timestamp))))
    (fiveam:is (null (output-errors "list_clusters" (result->json (list :clusters (list (snapshot-cluster snapshot)))))))
    (fiveam:is (null (output-errors "ask" (result->json (list :facts (snapshot-facts snapshot) :total 2)))))
    (fiveam:is (null (output-errors "get_gaps" (result->json (list :findings (list finding)
                                                                   :counts (json-object "frontier-stub" 1))))))
    (fiveam:is (null (output-errors "resolve_entity"
                                    (result->json (list :exact :null
                                                        :candidates (list (candidate* "h#pdp-11" 0.9 :trigram))
                                                        :resolver "lexical" :degraded :false)))))
    (fiveam:is (null (output-errors "get_review_feed" (result->json (list :events (list event) :next-since :null)))))
    (let ((entity (wire-form (first (snapshot-entities snapshot)))))
      (setf (gethash "missing_facets" entity) (vector "supertype"))
      (fiveam:is (null (output-errors "list_all" (result->json (list :entities (list entity) :total 1))))))
    (fiveam:is (null (output-errors "explain"
                                    (result->json
                                     (list :fact (first (snapshot-facts snapshot))
                                           :tree (json-object "fact_id" "01a24a3d-4a32-7352-b1d4-cc5c71d9ef80"
                                                              "status" "active" "support" "source"
                                                              "rule" 'null "source" "hc-schema"
                                                              "antecedents" (vector)))))))
    (fiveam:is (output-errors "ask" (result->json (list :facts (snapshot-facts snapshot)))))))

;;; Contract 1.1.0 (W7.1)

(fiveam:test contract-1.1-schemas
  (fiveam:is (input-valid-p "suggest_merge" "{'synth_cluster':'synth/common-mux@rev2'}" :synthesize))
  (fiveam:is (input-valid-p "suggest_merge" "{'synth_cluster':'synth/common-mux@rev2'}" :design))
  (fiveam:is (not (input-valid-p "suggest_merge" "{}")))
  (fiveam:is (not (input-valid-p "suggest_merge" "{'synth_cluster':'Synth Mux'}")))
  (fiveam:is (not (input-valid-p "suggest_merge" "{'synth_cluster':'synth/mux','limit':3}")))
  (fiveam:is (input-valid-p "define_type" "{'cluster':'design/common-mux-v0','type':'scenario','meta_kind':'scenario','expected_predicates':[{'slug':'realizes','cardinality':'multi','value_kind':'entity'}]}" :design))
  (let ((component (j "{'id':'dispatch-order:source/clim-2#inv-a','families':['dispatch-order'],'invariants':['source/clim-2#inv-a','source/gnu-emacs#inv-b'],'conflict_count':1,'source_entities':['source/clim-2#table','source/gnu-emacs#mode'],'suggested_operator':'merge','skeleton':{'operator':'merge'}}")))
    (fiveam:is (null (output-errors "suggest_merge" (json-object "synth_cluster" "synth/mux@rev1" "open_conflict_count" 1
                                                                 "components" (vector component)))))
    (fiveam:is (null (output-errors "suggest_merge" (json-object "synth_cluster" "synth/mux@rev1" "open_conflict_count" 0
                                                                 "components" (vector)))))
    (setf (gethash "suggested_operator" component) "split")
    (fiveam:is (output-errors "suggest_merge" (json-object "synth_cluster" "synth/mux@rev1" "open_conflict_count" 1
                                                           "components" (vector component)))
               "only merge and bridge-new are suggested"))
  (let* ((properties (gethash "properties" (gw::tool-output-schema (tool "diff_synthesis"))))
         (changed (gethash "items" (gethash "operator_changed" properties)))
         (conflicts (gethash "properties" (gethash "conflicts" properties))))
    (fiveam:is (equal '("carried" "introduced" "newly_resolved" "resolved" "still_open")
                      (sort (alexandria:hash-table-keys conflicts) #'string<)))
    (dolist (value '("inherited" "subsumed"))
      (fiveam:is (null (instance-errors (json-object "source_entity" "source/stumpwm#x" "from_operator" value
                                                     "to_operator" 'null)
                                        changed))))
    (fiveam:is (instance-errors (json-object "source_entity" "source/stumpwm#x" "from_operator" "adopted" "to_operator" 'null)
                                changed))))

(fiveam:test cq-pack-fixture-matches-the-engine-pack
  (let ((fixture (parse-json (uiop:read-file-string
                              (asdf:system-relative-pathname "cartulary" "fixtures/cq-packs/ui-multiplexer-core.json"))))
        (pack (cartulary.engine:find-competency-pack "ui-multiplexer-core")))
    (fiveam:is (equal (mapcar (lambda (question)
                                (list (competency-question-cq-code question)
                                      (mapcar #'vocab-string (competency-question-required-meta-kinds question))))
                              (competency-pack-questions pack))
                      (map 'list (lambda (question)
                                   (list (gethash "cq_code" question)
                                         (coerce (gethash "required_meta_kinds" question) 'list)))
                           (gethash "questions" fixture))))))

;;; Wave A Stage 1 contract checks

(fiveam:test wave-a-literal-datatype-predicate-def-and-schemas
  ;; Literal datatype conformance
  (fiveam:is (literal-value-matches-datatype-p 42 :integer))
  (fiveam:is (not (literal-value-matches-datatype-p "42" :integer)))
  (fiveam:is (literal-value-matches-datatype-p 3.14 :decimal))
  (fiveam:is (literal-value-matches-datatype-p 3 :decimal))
  (fiveam:is (not (literal-value-matches-datatype-p "3.14" :decimal)))
  (fiveam:is (literal-value-matches-datatype-p t :boolean))
  (fiveam:is (literal-value-matches-datatype-p nil :boolean))
  (fiveam:is (not (literal-value-matches-datatype-p 'null :boolean)))
  (fiveam:is (not (literal-value-matches-datatype-p 1 :boolean)))
  (fiveam:is (literal-value-matches-datatype-p "abc" :string))
  (fiveam:is (literal-value-matches-datatype-p "2026-12-09" :date))
  (fiveam:is (not (literal-value-matches-datatype-p 2026 :date)))
  (signals-validation ("object") (make-literal-object "not-int" :integer))
  (signals-validation ("object") (make-literal-object 1 :boolean))
  (fiveam:is (not (object-ref-p '(:literal "bad" :integer))))
  ;; Rich predicate-def round-trip (JSON, JSONL, TriG)
  (let* ((cluster (make-cluster-instance :layer-kind :general :id "typed-lab" :version 1))
         (pdef (make-instance 'predicate-def
                              :cluster-id "typed-lab" :slug "serial-no"
                              :cardinality :single :value-kind :literal
                              :description "Unique serial"
                              :literal-datatype :string
                              :domain-types '("device")
                              :allowed-values '("SN-1" "SN-2")
                              :unique-p t :read-only-p t
                              :default-value "SN-1"))
         (snap (make-cluster-snapshot :cluster cluster :predicate-defs (list pdef)))
         (jsonl (snapshot->jsonl-string snap))
         (reread (first (snapshot-predicate-defs (jsonl->snapshot jsonl))))
         (trig (with-output-to-string (out) (snapshot->trig snap out))))
    (fiveam:is (string= (json-string (wire-form pdef)) (json-string pdef)))
    (fiveam:is (eq :string (predicate-def-literal-datatype reread)))
    (fiveam:is (equal '("device") (predicate-def-domain-types reread)))
    (fiveam:is (equal '("SN-1" "SN-2") (predicate-def-allowed-values reread)))
    (fiveam:is-true (predicate-def-unique-p reread))
    (fiveam:is-true (predicate-def-read-only-p reread))
    (fiveam:is (equal "SN-1" (predicate-def-default-value reread)))
    (fiveam:is (search "literalDatatype" trig))
    (fiveam:is (search "readOnly" trig)))
  ;; Changeset :justification-detail update validation
  (let ((cs (make-changeset :cluster-id "x" :expected-version 1)))
    (fiveam:is (eq :justification-detail
                   (changeset-update cs :justification-detail
                                     :justification-id (make-uuid-v7)
                                     :detail (json-object "disabled" t))))
    (signals-validation ("justification_id")
      (changeset-update cs :justification-detail :justification-id "bad" :detail (json-object)))
    (signals-validation ("detail")
      (changeset-update cs :justification-detail :justification-id (make-uuid-v7) :detail "not-object")))
  ;; Tool schemas for mutate, unjustify, expected_version, and rich define_type
  (fiveam:is (gw::write-tool-p "mutate"))
  (fiveam:is (gw::write-tool-p "unjustify"))
  (fiveam:is (input-valid-p "mutate" "{'cluster':'hc','expected_version':3,'entities':[{'slug':'a','summary':'meta only'}],'facts':[]}"))
  (fiveam:is (input-valid-p "mutate" "{'cluster':'hc','untells':[{'fact_id':'01a24a3d-4a32-7352-b1d4-cc5c71d9ef80','reason':'fix'}]}"))
  (fiveam:is (input-valid-p "unjustify" "{'cluster':'hc','justification_id':'01a24a3d-4a32-7352-b1d4-cc5c71d9ef80','reason':'bad source','expected_version':2}"))
  (fiveam:is (input-valid-p "tell" "{'cluster':'hc','source_ref':'doc','expected_version':1,'facts':[{'subject':'a','predicate':'p','object':{'literal':1}}]}"))
  (fiveam:is (input-valid-p "untell" "{'cluster':'hc','fact_id':'01a24a3d-4a32-7352-b1d4-cc5c71d9ef80','reason':'r','expected_version':1}"))
  (fiveam:is (input-valid-p "define_type" "{'cluster':'hc','type':'device','expected_version':0,'expected_predicates':[{'slug':'code','cardinality':'single','value_kind':'literal','literal_datatype':'string','domain_types':['device'],'allowed_values':['A','B'],'unique':true,'read_only':true,'default_value':'A'}]}"))
  (fiveam:is (gw::write-tool-p "import_cluster"))
  (fiveam:is (input-valid-p "import_cluster" "{'cluster':'hc','jsonl':'{}','if_exists':'replace'}"))
  (fiveam:is (not (input-valid-p "import_cluster" "{'cluster':'hc','jsonl':'{}','if_exists':'merge'}"))))

;;; Pillar A4: Shared export parameters, Statice 466, and Joshua 237.3 unit tests

(defun ensure-mock-export-packages ()
  "Ensure Genera/Statice/Joshua packages exist so CL:READ can parse exported forms in SBCL."
  (flet ((ensure-pkg (name exports)
           (let ((pkg (or (find-package name) (make-package name :use '()))))
             (dolist (sym-name exports)
               (export (intern sym-name pkg) pkg)))))
    (ensure-pkg "LISP" '("INTEGER" "SINGLE-FLOAT" "DOUBLE-FLOAT" "NIL"))
    (ensure-pkg "SCL" '("BOOLEAN"))
    (ensure-pkg "STATICE-MODEL" '("THE-NULL-VALUE"))
    (ensure-pkg "LTMS" '("LTMS-PREDICATE-MODEL"))))

(defun read-all-lisp-forms (text)
  (ensure-mock-export-packages)
  (let ((*read-eval* nil)
        (*package* (find-package :cartulary.tests)))
    (with-input-from-string (in text)
      (loop for form = (read in nil :eof)
            until (eq form :eof)
            collect form))))

(defun ascii-7bit-p (text)
  (every (lambda (c) (<= (char-code c) 127)) text))

(defun pillar-a4-rich-snapshot ()
  "Rich snapshot covering typed schema cards, typed predicate-defs, undeclared predicates,
absent facts, retracted facts, multi-support & rule justifications, anchor batches, and UTF-8 prose."
  (let* ((cid "nh-test")
         (em (string (code-char #x2014)))
         (lquote (string (code-char #x201C)))
         (rquote (string (code-char #x201D)))
         (cluster (make-cluster-instance :layer-kind :general :id cid
                                         :description (format nil "NetHack ~A ~Adragon~A test" em lquote rquote)
                                         :prefix "nh" :version 4 :gate-status :draft
                                         :created-at "2026-12-09T01:00:00.000Z"))
         (sc-thing (make-instance 'schema-card :cluster-id cid :type-slug "thing" :meta-kind :concept
                                               :expected-predicates '("weight")
                                               :updated-at "2026-12-09T01:00:01.000Z"))
         (sc-item (make-instance 'schema-card :cluster-id cid :type-slug "item" :parent-type-slug "thing"
                                              :meta-kind :concept
                                              :expected-predicates '("ac-base" "spawn-rate" "magical" "grants-intrinsic" "notes")
                                              :updated-at "2026-12-09T01:00:01.000Z"))
         (sc-intrinsic (make-instance 'schema-card :cluster-id cid :type-slug "intrinsic" :meta-kind :concept
                                                   :expected-predicates '("blocks-attack")
                                                   :updated-at "2026-12-09T01:00:01.000Z"))
         (sc-attack (make-instance 'schema-card :cluster-id cid :type-slug "attack-type" :meta-kind :concept
                                                :expected-predicates '()
                                                :updated-at "2026-12-09T01:00:01.000Z"))
         (sc-monster (make-instance 'schema-card :cluster-id cid :type-slug "monster" :meta-kind :concept
                                                 :expected-predicates '("deals-attack" "conveys-intrinsic")
                                                 :updated-at "2026-12-09T01:00:01.000Z"))
         (pdefs (list
                 (make-instance 'predicate-def :cluster-id cid :slug "weight" :cardinality :single
                                               :value-kind :literal :literal-datatype :integer :domain-types '("thing"))
                 (make-instance 'predicate-def :cluster-id cid :slug "ac-base" :cardinality :single
                                               :value-kind :literal :literal-datatype :integer :domain-types '("item"))
                 (make-instance 'predicate-def :cluster-id cid :slug "spawn-rate" :cardinality :single
                                               :value-kind :literal :literal-datatype :decimal :domain-types '("item"))
                 (make-instance 'predicate-def :cluster-id cid :slug "magical" :cardinality :single
                                               :value-kind :literal :literal-datatype :boolean :domain-types '("item"))
                 (make-instance 'predicate-def :cluster-id cid :slug "notes" :cardinality :single
                                               :value-kind :literal :literal-datatype :string :domain-types '("item"))
                 (make-instance 'predicate-def :cluster-id cid :slug "grants-intrinsic" :cardinality :multi
                                               :value-kind :entity :domain-types '("item") :range-types '("intrinsic"))
                 (make-instance 'predicate-def :cluster-id cid :slug "blocks-attack" :cardinality :multi
                                               :value-kind :entity :domain-types '("intrinsic") :range-types '("attack-type"))
                 (make-instance 'predicate-def :cluster-id cid :slug "deals-attack" :cardinality :multi
                                               :value-kind :entity :domain-types '("monster") :range-types '("attack-type"))
                 (make-instance 'predicate-def :cluster-id cid :slug "conveys-intrinsic" :cardinality :multi
                                               :value-kind :entity :domain-types '("monster") :range-types '("intrinsic"))))
         (a1-id "01a24a3d-4a32-7000-8000-0000000000a1")
         (a2-id "01a24a3d-4a32-7000-8000-0000000000a2")
         (anchors (list
                   (make-instance 'source-anchor :id a1-id :cluster-id cid :anchor-key "src:objects.c"
                                                 :kind :source-file :locator "src/objects.c:10" :title "objects.c"
                                                 :coverage-status :cataloged)
                   (make-instance 'source-anchor :id a2-id :cluster-id cid :anchor-key "src:monst.c"
                                                 :kind :source-file :locator "src/monst.c:20" :title "monst.c"
                                                 :coverage-status :cataloged)))
         (e-scales (make-entity :cluster-id cid :slug "silver-scales" :canonical-name (format nil "Silver Scales ~A Mail" em)
                                :aliases '("SDSM") :summary (format nil "Grants ~Areflection~A." lquote rquote)
                                :type-slug "item" :meta-kind :concept
                                :created-by "cat" :created-at "2026-12-09T01:00:02.000Z"))
         (e-refl (make-entity :cluster-id cid :slug "reflection" :canonical-name "Reflection"
                              :type-slug "intrinsic" :meta-kind :concept
                              :created-by "cat" :created-at "2026-12-09T01:00:02.000Z"))
         (e-cold (make-entity :cluster-id cid :slug "attack-cold" :canonical-name "Cold Breath"
                              :type-slug "attack-type" :meta-kind :concept
                              :created-by "cat" :created-at "2026-12-09T01:00:02.000Z"))
         (e-dragon (make-entity :cluster-id cid :slug "silver-dragon" :canonical-name "Silver Dragon"
                                :type-slug "monster" :meta-kind :concept
                                :created-by "cat" :created-at "2026-12-09T01:00:03.000Z"))
         (e-isolated (make-entity :cluster-id cid :slug "lonely-rock" :canonical-name "Lonely Rock"
                                  :type-slug "thing" :meta-kind :concept
                                  :created-by "cat" :created-at "2026-12-09T01:00:03.000Z"))
         (f1-id "01a24a3d-4a32-7000-8000-0000000000f1")
         (f2-id "01a24a3d-4a32-7000-8000-0000000000f2")
         (f3-id "01a24a3d-4a32-7000-8000-0000000000f3")
         (f4-id "01a24a3d-4a32-7000-8000-0000000000f4")
         (f5-id "01a24a3d-4a32-7000-8000-0000000000f5")
         (f6-id "01a24a3d-4a32-7000-8000-0000000000f6")
         (f7-id "01a24a3d-4a32-7000-8000-0000000000f7")
         (f8-id "01a24a3d-4a32-7000-8000-0000000000f8")
         (f9-id "01a24a3d-4a32-7000-8000-0000000000f9")
         (f10-id "01a24a3d-4a32-7000-8000-0000000000fa")
         (facts (list
                 ;; Active entity ref + shared 2-anchor batch + trivial source justification
                 (make-instance 'fact :id f1-id :cluster-id cid :subject (entity-qid e-scales)
                                      :predicate "grants-intrinsic" :object (make-entity-object (entity-qid e-refl))
                                      :anchor-ids (list a1-id a2-id) :asserted-by "cat" :source-ref "objects.c"
                                      :created-at "2026-12-09T01:00:02.000Z")
                 ;; Active integer + same 2-anchor batch -> deduplicates into 1 batch!
                 (make-instance 'fact :id f2-id :cluster-id cid :subject (entity-qid e-scales)
                                      :predicate "ac-base" :object (make-literal-object 9 :integer)
                                      :anchor-ids (list a1-id a2-id) :asserted-by "cat" :source-ref "objects.c"
                                      :created-at "2026-12-09T01:00:02.000Z")
                 ;; Active decimal
                 (make-instance 'fact :id f3-id :cluster-id cid :subject (entity-qid e-scales)
                                      :predicate "spawn-rate" :object (make-literal-object 0.25d0 :decimal)
                                      :asserted-by "cat" :source-ref "objects.c"
                                      :created-at "2026-12-09T01:00:02.000Z")
                 ;; Active boolean
                 (make-instance 'fact :id f4-id :cluster-id cid :subject (entity-qid e-scales)
                                      :predicate "magical" :object (make-literal-object t :boolean)
                                      :asserted-by "cat" :source-ref "objects.c"
                                      :created-at "2026-12-09T01:00:02.000Z")
                 ;; Active string with em-dash & smart quotes + multi-support justifications
                 (make-instance 'fact :id f5-id :cluster-id cid :subject (entity-qid e-scales)
                                      :predicate "notes"
                                      :object (make-literal-object (format nil "Reflects beams ~A ~Aalways~A" em lquote rquote) :string)
                                      :asserted-by "cat" :source-ref "objects.c"
                                      :created-at "2026-12-09T01:00:02.000Z")
                 ;; Active 2-hop edge: reflection -> attack-cold
                 (make-instance 'fact :id f6-id :cluster-id cid :subject (entity-qid e-refl)
                                      :predicate "blocks-attack" :object (make-entity-object (entity-qid e-cold))
                                      :asserted-by "cat" :source-ref "zap.c"
                                      :created-at "2026-12-09T01:00:02.000Z")
                 ;; Active explicit absent fact on silver-dragon
                 (make-instance 'fact :id f7-id :cluster-id cid :subject (entity-qid e-dragon)
                                      :predicate "conveys-intrinsic" :object (make-absent-object)
                                      :asserted-by "cat" :source-ref "monst.c"
                                      :created-at "2026-12-09T01:00:03.000Z")
                 ;; Active undeclared predicate (tests fallback in :domain-466 and inference in :joshua)
                 (make-instance 'fact :id f8-id :cluster-id cid :subject (entity-qid e-scales)
                                      :predicate "custom-tag" :object (make-literal-object "dragon-gear" :string)
                                      :asserted-by "cat" :source-ref "notes"
                                      :created-at "2026-12-09T01:00:03.000Z")
                 ;; Retracted fact (must be excluded when status=:active and listed in Joshua :retracted-ids!)
                 (make-instance 'fact :id f9-id :cluster-id cid :subject (entity-qid e-dragon)
                                      :predicate "deals-attack" :object (make-entity-object (entity-qid e-cold))
                                      :status :retracted :asserted-by "cat" :source-ref "old"
                                      :created-at "2026-12-09T01:00:02.000Z"
                                      :retracted-at "2026-12-09T01:00:04.000Z")
                 ;; Active fact on isolated entity
                 (make-instance 'fact :id f10-id :cluster-id cid :subject (entity-qid e-isolated)
                                      :predicate "weight" :object (make-literal-object 10 :integer)
                                      :asserted-by "cat" :source-ref "objects.c"
                                      :created-at "2026-12-09T01:00:03.000Z")))
         (justs (list
                 ;; Trivial 1:1 0-antecedent :source justification (should be omitted under :auto)
                 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000101"
                                               :fact-id f1-id :support :source
                                               :created-at "2026-12-09T01:00:02.000Z")
                 ;; Trivial 1:1 with Wave A redundant detail (should ALSO be omitted under :auto)
                 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000102"
                                               :fact-id f2-id :support :source
                                               :detail (json-object "source_ref" "objects.c" "asserted_by" "cat"
                                                                    "anchor_ids" (vector a1-id a2-id))
                                               :created-at "2026-12-09T01:00:02.000Z")
                 ;; Multi-support justifications on f5 (BOTH must be kept under :auto)
                 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000103"
                                               :fact-id f5-id :support :source :created-at "2026-12-09T01:00:02.000Z")
                 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000104"
                                               :fact-id f5-id :support :source :created-at "2026-12-09T01:00:03.000Z")
                 ;; Derived rule justification with antecedent (must be kept under :auto)
                 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000105"
                                               :fact-id f6-id :support :rule :rule-name "intrinsic-rule"
                                               :antecedents (list f1-id) :created-at "2026-12-09T01:00:02.000Z")
                 ;; Disabled justification (must be kept under :auto)
                 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000106"
                                               :fact-id f3-id :support :source
                                               :detail (json-object "disabled" t "reason" "stale")
                                               :created-at "2026-12-09T01:00:02.000Z"))))
    (make-cluster-snapshot :cluster cluster
                           :entities (list e-scales e-refl e-cold e-dragon e-isolated)
                           :facts facts
                           :justifications justs
                           :schema-cards (list sc-thing sc-item sc-intrinsic sc-attack sc-monster)
                           :predicate-defs pdefs
                           :anchors anchors)))

(fiveam:test export-shared-query-parameters
  (let ((snap (pillar-a4-rich-snapshot)))
    ;; 1. status=:active filters out retracted fact f9
    (let* ((all-snap (jsonl->snapshot (snapshot->jsonl-string snap :status :all)))
           (act-snap (jsonl->snapshot (snapshot->jsonl-string snap :status :active))))
      (fiveam:is (= 10 (length (snapshot-facts all-snap))))
      (fiveam:is (= 9 (length (snapshot-facts act-snap))))
      (fiveam:is (null (find :retracted (snapshot-facts act-snap) :key #'fact-status))))
    ;; 2. encoding=:ascii-lossy and :ascii-json-escape
    (let* ((lossy (snapshot->jsonl-string snap :encoding :ascii-lossy))
           (escaped (snapshot->jsonl-string snap :encoding :ascii-json-escape))
           (decoded (jsonl->snapshot escaped)))
      (fiveam:is-true (ascii-7bit-p lossy))
      (fiveam:is (search "--" lossy))
      (fiveam:is-true (ascii-7bit-p escaped))
      (fiveam:is (search "\\u2014" escaped))
      (fiveam:is (string= (cluster-description (snapshot-cluster snap))
                          (cluster-description (snapshot-cluster decoded)))
                 "ascii-json-escape JSONL round-trips Unicode losslessly"))
    ;; 3. subgraph + hops + closed
    (let* ((h0 (jsonl->snapshot (snapshot->jsonl-string snap :subgraph "silver-scales" :hops 0 :closed t)))
           (h1 (jsonl->snapshot (snapshot->jsonl-string snap :subgraph "silver-scales" :hops 1 :closed t)))
           (h1-open (jsonl->snapshot (snapshot->jsonl-string snap :subgraph "silver-scales" :hops 1 :closed nil))))
      ;; At 0 hops closed: only silver-scales; grants-intrinsic (to reflection) is excluded by closure
      (fiveam:is (equal '("nh-test#silver-scales") (mapcar #'entity-qid (snapshot-entities h0))))
      (fiveam:is (not (find "grants-intrinsic" (snapshot-facts h0) :key #'fact-predicate :test #'string=)))
      ;; Parent schema card "thing" is transitively included alongside "item"!
      (fiveam:is (equal '("item" "thing") (sort (mapcar #'schema-card-type-slug (snapshot-schema-cards h0)) #'string<)))
      ;; At 1 hop closed: silver-scales + reflection; blocks-attack (to attack-cold) excluded by closure
      (fiveam:is (equal '("nh-test#reflection" "nh-test#silver-scales")
                        (sort (mapcar #'entity-qid (snapshot-entities h1)) #'string<)))
      (fiveam:is (find "grants-intrinsic" (snapshot-facts h1) :key #'fact-predicate :test #'string=))
      (fiveam:is (not (find "blocks-attack" (snapshot-facts h1) :key #'fact-predicate :test #'string=)))
      ;; Referenced source anchors included
      (fiveam:is (= 2 (length (snapshot-anchors h1))))
      ;; At 1 hop open (closed=nil): blocks-attack from reflection IS included even though attack-cold is outside
      (fiveam:is (find "blocks-attack" (snapshot-facts h1-open) :key #'fact-predicate :test #'string=)))
    ;; 4. justifications=:auto omits trivial 1:1 :source (f1, f2) but keeps multi-support (f5), rule (f6), disabled (f3)
    (let* ((auto-snap (jsonl->snapshot (snapshot->jsonl-string snap :justifications :auto)))
           (auto-jids (sort (mapcar #'justification-id (snapshot-justifications auto-snap)) #'string<)))
      (fiveam:is (equal '("01a24a3d-4a32-7000-8000-000000000103"
                          "01a24a3d-4a32-7000-8000-000000000104"
                          "01a24a3d-4a32-7000-8000-000000000105"
                          "01a24a3d-4a32-7000-8000-000000000106")
                        auto-jids)))
    ;; 5. dedup_anchors=:batches deduplicates repeated anchor arrays and round-trips losslessly through jsonl->snapshot
    (let* ((batched-text (snapshot->jsonl-string snap :dedup-anchors :batches))
           (lines (remove "" (uiop:split-string batched-text :separator '(#\Newline)) :test #'string=))
           (batch-lines (remove-if-not (lambda (l) (equal "anchor-batch" (gethash "record" (parse-json l)))) lines))
           (restored (jsonl->snapshot batched-text))
           (omitted (jsonl->snapshot (snapshot->jsonl-string snap :dedup-anchors :omit))))
      (fiveam:is (= 1 (length batch-lines)) "f1 and f2 share 1 deduplicated anchor-batch")
      (fiveam:is (string= (snapshot->jsonl-string snap) (snapshot->jsonl-string restored))
                 "dedup_anchors=:batches round-trips losslessly via jsonl->snapshot")
      (fiveam:is (null (snapshot-anchors omitted)))
      (fiveam:is (every (lambda (f) (null (fact-anchor-ids f))) (snapshot-facts omitted))))))

(fiveam:test export-statice-466-reified-and-domain
  (let ((snap (pillar-a4-rich-snapshot)))
    ;; Helper to check universal Statice 466 invariants on parsed Lisp forms
    (labels ((check-statice-invariants (text)
               (fiveam:is-true (ascii-7bit-p text) "Statice 466 export must be 7-bit ASCII")
               (let* ((forms (read-all-lisp-forms text))
                      (rel-types (make-hash-table :test 'equal))
                      (seen-commit nil)
                      (seen-sdinfo nil)
                      (seen-areas nil)
                      (entity-count 0)
                      (data-count 0))
                 (dolist (form forms)
                   (case (first form)
                     (:commit-domains (setf seen-commit t))
                     (:relation
                      (let ((rname (second form))
                            (atts (fifth form)))
                        (when (string= rname "%%$sdinfo") (setf seen-sdinfo t))
                        (when (string= rname "%%$areas") (setf seen-areas t))
                        (let ((att-ht (make-hash-table :test 'equal)))
                          (dolist (a atts) (setf (gethash (first a) att-ht) (second a)))
                          (setf (gethash rname rel-types) att-ht))))
                     (:index
                      ;; CRITICAL Statice 466 invariant: NEVER index SCL:BOOLEAN!
                      (let* ((rname (second form))
                             (att-ht (gethash rname rel-types)))
                        (dolist (aname (fifth form))
                          (let ((atype (and att-ht (gethash aname att-ht))))
                            (fiveam:is (not (and (symbolp atype)
                                                 (string= (symbol-name atype) "BOOLEAN")))
                                       "Statice 466 forbids indexing SCL:BOOLEAN on ~A.~A" rname aname)))))
                     (:entity
                      (incf entity-count)
                      (destructuring-bind (dom rid w1 w2 w3 cluster-arg) (second form)
                        (declare (ignore dom cluster-arg))
                        (fiveam:is (and (integerp rid) (>= rid 1000)))
                        (dolist (w (list w1 w2 w3))
                          (fiveam:is (and (integerp w) (<= 1 w #x7FFFFFFF))
                                     "UID word ~S must be positive 31-bit integer" w))))
                     (:relation-data (incf data-count))))
                 (fiveam:is-true seen-commit)
                 (fiveam:is-true seen-sdinfo)
                 (fiveam:is-true seen-areas)
                 (fiveam:is (plusp entity-count))
                 (fiveam:is (plusp data-count))
                 forms)))
      ;; 1. :reified-466 profile
      (let* ((reified-1 (with-output-to-string (out)
                          (write-snapshot :statice snap out :profile :reified-466 :justifications :auto)))
             (reified-2 (with-output-to-string (out)
                          (write-snapshot :statice snap out :profile :reified-466 :justifications :auto)))
             (forms (check-statice-invariants reified-1)))
        (fiveam:is (string= reified-1 reified-2) "Statice export must be deterministic")
        (fiveam:is (search "STATICE-MODEL::THE-NULL-VALUE" reified-1)
                   "Nullable SCL:BOOLEAN uses STATICE-MODEL::THE-NULL-VALUE")
        (fiveam:is (search "%$NH-ANCHOR-BATCH-ANCHORS" reified-1))
        (fiveam:is (search "%$NH-JUSTIFICATION-ANTECEDENTS" reified-1))
        ;; Verify 1 anchor batch entity and 4 materialized non-trivial justifications under :auto
        (fiveam:is (= 1 (count-if (lambda (f) (and (eq (first f) :entity)
                                                   (string= (first (second f)) "NH-ANCHOR-BATCH")))
                                  forms)))
        (fiveam:is (= 4 (count-if (lambda (f) (and (eq (first f) :entity)
                                                   (string= (first (second f)) "NH-JUSTIFICATION")))
                                  forms))))
      ;; 2. :domain-466 profile
      (let* ((domain-text (with-output-to-string (out)
                            (write-snapshot :statice snap out :profile :domain-466)))
             (forms (check-statice-invariants domain-text))
             (domain-defs (loop for f in forms when (eq (first f) :domain) collect (first (second f))))
             (item-rel (find-if (lambda (f) (and (eq (first f) :relation) (string= (second f) "ITEM"))) forms)))
        (dolist (expected '("NH-ENTITY" "THING" "ITEM" "INTRINSIC" "ATTACK-TYPE" "MONSTER" "EXTENSION-FACT"))
          (fiveam:is (member expected domain-defs :test #'string=) "Domain ~A synthesized" expected))
        (fiveam:is-true item-rel)
        ;; Verify typed slots on ITEM: AC-BASE -> LISP:INTEGER, SPAWN-RATE -> LISP:SINGLE-FLOAT, MAGICAL -> SCL:BOOLEAN
        (let ((atts (fifth item-rel)))
          (fiveam:is (equal "INTEGER" (symbol-name (second (assoc "AC-BASE" atts :test #'string=)))))
          (fiveam:is (equal "SINGLE-FLOAT" (symbol-name (second (assoc "SPAWN-RATE" atts :test #'string=)))))
          (fiveam:is (equal "BOOLEAN" (symbol-name (second (assoc "MAGICAL" atts :test #'string=)))))
          (fiveam:is (equal "STRING" (symbol-name (second (assoc "NOTES" atts :test #'string=))))))
        ;; Multi-valued entity relation -> binary %$ITEM-GRANTS-INTRINSIC with range INTRINSIC!
        (fiveam:is (search "%$ITEM-GRANTS-INTRINSIC" domain-text))
        ;; Undeclared predicate (custom-tag), absent fact (conveys-intrinsic), and retracted fact fall back to EXTENSION-FACT!
        (fiveam:is (>= (count-if (lambda (f) (and (eq (first f) :entity)
                                                  (string= (first (second f)) "EXTENSION-FACT")))
                                 forms)
                       3))))))

(fiveam:test export-joshua-per-predicate-and-typed-generic
  (let ((snap (pillar-a4-rich-snapshot)))
    ;; 1. :per-predicate + :ltms (default)
    (let* ((pp-ltms (with-output-to-string (out)
                      (write-snapshot :joshua snap out :mode :per-predicate :tms :ltms)))
           (forms (read-all-lisp-forms pp-ltms)))
      (fiveam:is-true (ascii-7bit-p pp-ltms) "Joshua default encoding is 7-bit ASCII")
      (fiveam:is (search "--" pp-ltms) "em-dash normalized to --")
      (fiveam:is (search "ltms:ltms-predicate-model" pp-ltms))
      (fiveam:is (search "(in-package " pp-ltms))
      (fiveam:is (search "(define-predicate grants-intrinsic (item intrinsic)" pp-ltms))
      (fiveam:is (search "(define-predicate absent-fact (subject predicate)" pp-ltms))
      (fiveam:is (search "(tell [grants-intrinsic silver-scales reflection] :justification :premise)" pp-ltms))
      (fiveam:is (search "(tell [absent-fact silver-dragon conveys-intrinsic] :justification :premise)" pp-ltms))
      ;; Retracted fact f9 (deals-attack silver-dragon attack-cold) MUST NOT be told by default (status defaults :active)!
      (fiveam:is (not (search "(tell [deals-attack silver-dragon attack-cold]" pp-ltms)))
      (fiveam:is (search "01a24a3d-4a32-7000-8000-0000000000f9" pp-ltms) "retracted-id recorded in manifest")
      (fiveam:is (plusp (length forms))))
    ;; 2. :per-predicate + :default + :utf8
    (let* ((pp-def (with-output-to-string (out)
                     (write-snapshot :joshua snap out :mode :per-predicate :tms :default :encoding :utf8))))
      (fiveam:is (search "default-predicate-model" pp-def))
      (fiveam:is (search (string (code-char #x2014)) pp-def) "explicit :utf8 preserves em-dash"))
    ;; 3. :typed-generic streaming S-expression format
    (let* ((tg (with-output-to-string (out)
                 (write-snapshot :joshua snap out :mode :typed-generic)))
           (forms (read-all-lisp-forms tg))
           (manifest (first forms)))
      (fiveam:is-true (ascii-7bit-p tg))
      (fiveam:is (eq :manifest (first manifest)))
      (fiveam:is (equal "nh-test" (getf (rest manifest) :cluster)))
      (fiveam:is (= 4 (getf (rest manifest) :version)))
      (fiveam:is (equal '("01a24a3d-4a32-7000-8000-0000000000f9") (getf (rest manifest) :retracted-ids)))
      ;; Verify all typed tags (:e :r :s :i :f :b :a) and left-to-right (subj pred val fact-id) order
      (fiveam:is (find-if (lambda (f) (and (eq (first f) :e) (eq (second f) 'silver-scales))) forms))
      (fiveam:is (find-if (lambda (f) (and (eq (first f) :r)
                                           (eq (second f) 'silver-scales)
                                           (eq (third f) 'grants-intrinsic)
                                           (eq (fourth f) 'reflection)
                                           (equal (fifth f) "01a24a3d-4a32-7000-8000-0000000000f1")))
                          forms))
      (fiveam:is (find-if (lambda (f) (and (eq (first f) :i)
                                           (eq (second f) 'silver-scales)
                                           (eq (third f) 'ac-base)
                                           (eql (fourth f) 9)))
                          forms))
      (fiveam:is (find-if (lambda (f) (and (eq (first f) :b)
                                           (eq (second f) 'silver-scales)
                                           (eq (third f) 'magical)
                                           (eq (fourth f) t)))
                          forms))
      (fiveam:is (find-if (lambda (f) (and (eq (first f) :s)
                                           (eq (second f) 'silver-scales)
                                           (eq (third f) 'notes)))
                          forms))
      (fiveam:is (find-if (lambda (f) (and (eq (first f) :a)
                                           (eq (second f) 'silver-dragon)
                                           (eq (third f) 'conveys-intrinsic)
                                           (equal (fourth f) "01a24a3d-4a32-7000-8000-0000000000f7")))
                          forms))
      ;; Retracted fact must NOT appear in active fact rows
      (fiveam:is (not (find-if (lambda (f) (and (member (first f) '(:r :s :i :f :b :a))
                                                (equal (car (last f)) "01a24a3d-4a32-7000-8000-0000000000f9")))
                               forms))))))

;;; Wave B contract checks (rule record, out_antecedents, Joshua defrule export, schemas)

(fiveam:test wave-b-rule-out-antecedents-export-and-schemas
  ;; 1. rule record + justification.out_antecedents JSONL, TriG, and Joshua defrule export
  (let* ((cid "nh-waveb")
         (cluster (make-cluster-instance :layer-kind :general :id cid :version 2
                                         :created-at "2026-12-09T18:00:00.000Z"))
         (e1 (make-entity :cluster-id cid :slug "red-dsm" :canonical-name "Red DSM" :type-slug "armor"))
         (e2 (make-entity :cluster-id cid :slug "fire-res" :canonical-name "Fire Resistance" :type-slug "intrinsic"))
         (e3 (make-entity :cluster-id cid :slug "fire-breath" :canonical-name "Fire Breath" :type-slug "attack"))
         (f1-id "01a24a3d-4a32-7000-8000-000000000b01")
         (f2-id "01a24a3d-4a32-7000-8000-000000000b02")
         (f-exc-id "01a24a3d-4a32-7000-8000-000000000b03")
         (f1 (make-instance 'fact :id f1-id :cluster-id cid :subject (entity-qid e1)
                                  :predicate "grants-intrinsic" :object (make-entity-object (entity-qid e2))
                                  :source-ref "objects.c"))
         (f2 (make-instance 'fact :id f2-id :cluster-id cid :subject (entity-qid e2)
                                  :predicate "blocks-attack" :object (make-entity-object (entity-qid e3))
                                  :source-ref "zap.c"))
         (j-out (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000b10"
                                              :fact-id f2-id :support :rule :rule-name "default-block"
                                              :antecedents (list f1-id)
                                              :out-antecedents (list f-exc-id)))
         (r-bw (make-instance 'rule :cluster-id cid :name "armor-blocks-attack"
                                    :direction :backward :importance 10
                                    :body (j "{'and':[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'},{'subject':'?i','predicate':'blocks-attack','object':'?atk'}]}")
                                    :head (j "{'subject':'?a','predicate':'blocks-attack','object':'?atk'}")
                                    :enabled-p t :description "Armor blocks attacks via its intrinsic"
                                    :created-by "author" :created-at "2026-12-09T18:00:01.000Z"))
         (r-fw (make-instance 'rule :cluster-id cid :name "default-safe"
                                    :direction :forward :importance 5.5d0
                                    :body (j "{'and':[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'},{'not':[{'subject':'?a','predicate':'cursed','object':{'literal':true}}]}]}")
                                    :head (j "{'subject':'?a','predicate':'safe-armor','object':{'literal':true}}")
                                    :enabled-p t :created-by "author" :created-at "2026-12-09T18:00:02.000Z"))
         (snap (make-cluster-snapshot :cluster cluster :entities (list e1 e2 e3)
                                      :facts (list f1 f2) :justifications (list j-out)
                                      :rules (list r-bw r-fw)))
         (jsonl (snapshot->jsonl-string snap))
         (reread (jsonl->snapshot jsonl))
         (auto-snap (jsonl->snapshot (snapshot->jsonl-string snap :justifications :auto)))
         (trig (with-output-to-string (out) (snapshot->trig snap out)))
         (joshua (with-output-to-string (out) (write-snapshot :joshua snap out :mode :per-predicate))))
    (fiveam:is (string= (json-string (wire-form r-bw)) (json-string r-bw)))
    (fiveam:is (string= (json-string (wire-form j-out)) (json-string j-out)))
    (fiveam:is (= 2 (length (snapshot-rules reread))))
    (fiveam:is (equal (list f-exc-id) (justification-out-antecedents (first (snapshot-justifications reread)))))
    (fiveam:is (= 1 (length (snapshot-justifications auto-snap)))
               "justifications=:auto preserves justification with out_antecedents")
    (fiveam:is (string= jsonl (snapshot->jsonl-string reread)))
    (fiveam:is (search "outAntecedents" trig))
    (fiveam:is (search "armor-blocks-attack" trig))
    ;; Joshua exporter emits real (defrule ...) forms with direction & importance!
    (fiveam:is (search "(defrule armor-blocks-attack (:backward :importance 10)" joshua))
    (fiveam:is (search "(defrule default-safe (:forward :importance 5.5" joshua))
    (fiveam:is (search "[grants-intrinsic ?a ?i]" joshua))
    (fiveam:is (plusp (length (read-all-lisp-forms joshua)))))
  ;; 2. Changeset :rule-delete op validation
  (let ((cs (make-changeset :cluster-id "hc" :expected-version 1)))
    (fiveam:is (eq :rule-delete (changeset-update cs :rule-delete :cluster-id "hc" :name "my-rule")))
    (signals-validation ("name") (changeset-update cs :rule-delete :cluster-id "hc" :name "Bad Rule")))
  ;; 3. Wave B tool schemas (query, ask with clauses, define_rule, list_rules, undefine_rule)
  (fiveam:is (not (gw::write-tool-p "query")))
  (fiveam:is (not (gw::write-tool-p "list_rules")))
  (fiveam:is (gw::write-tool-p "define_rule"))
  (fiveam:is (gw::write-tool-p "undefine_rule"))
  (fiveam:is (input-valid-p "query" "{'cluster':'nh','clauses':[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'}],'select':['?a','?i'],'order_by':[{'var':'?a','direction':'asc'}],'limit':10,'offset':0,'include_proofs':true,'include_imports':true}"))
  (fiveam:is (not (input-valid-p "query" "{'cluster':'nh'}")))
  (fiveam:is (input-valid-p "ask" "{'cluster':'nh','clauses':[{'subject':'?a','predicate':'p','object':'?b'}],'include_proofs':true,'include_imports':true}"))
  (fiveam:is (not (input-valid-p "ask" "{'cluster':'nh'}")))
  (fiveam:is (input-valid-p "define_rule" "{'cluster':'nh','name':'r1','direction':'backward','importance':10,'body':{'subject':'?x','predicate':'p','object':'?y'},'head':{'subject':'?x','predicate':'q','object':'?y'},'expected_version':1}"))
  (fiveam:is (not (input-valid-p "define_rule" "{'cluster':'nh','name':'r1','direction':'sideways','body':{},'head':{}}")))
  (fiveam:is (input-valid-p "list_rules" "{'cluster':'nh','direction':'forward','enabled_only':true}"))
  (fiveam:is (input-valid-p "undefine_rule" "{'cluster':'nh','name':'r1','expected_version':2}")))

;;; Wave C contract checks: tombstoned entities, multi-parent schema-cards, Statice/Joshua round-trip parsers, schemas

(fiveam:test wave-c-lifecycle-schema-and-roundtrip-contract
  ;; 1. entity.tombstoned + schema-card.parent_types JSONL & TriG round-trip
  (let* ((cid "wave-c-contract")
         (cluster (make-cluster-instance :layer-kind :general :id cid :version 3
                                         :description "Wave C contract"
                                         :created-at "2026-12-09T19:00:00.000Z"))
         (e1 (make-entity :cluster-id cid :slug "alpha" :canonical-name "Alpha"
                          :type-slug "hybrid" :aliases '("a1") :tombstoned-p nil))
         (e2 (make-entity :cluster-id cid :slug "beta" :canonical-name "Beta"
                          :type-slug "hybrid" :tombstoned-p t))
         (sc-a (make-instance 'schema-card :cluster-id cid :type-slug "base-a"
                                           :expected-predicates '("p-a")))
         (sc-b (make-instance 'schema-card :cluster-id cid :type-slug "base-b"
                                           :expected-predicates '("p-b")))
         (sc-h (make-instance 'schema-card :cluster-id cid :type-slug "hybrid"
                                           :parent-type-slug "base-a"
                                           :parent-type-slugs '("base-a" "base-b")
                                           :expected-predicates '("p-h")))
         (pd-a (make-instance 'predicate-def :cluster-id cid :slug "p-a"
                                             :cardinality :single :value-kind :literal :literal-datatype :integer))
         (f1 (make-instance 'fact :id "01a24a3d-4a32-7000-8000-000000000c01" :cluster-id cid
                                  :subject (entity-qid e1) :predicate "p-a"
                                  :object (make-literal-object 42 :integer)
                                  :source-ref "spec" :confidence 0.9))
         (f2 (make-instance 'fact :id "01a24a3d-4a32-7000-8000-000000000c02" :cluster-id cid
                                  :subject (entity-qid e1) :predicate "links-to"
                                  :object (make-entity-object (entity-qid e2))
                                  :source-ref "spec"))
         (j1 (make-instance 'justification :id "01a24a3d-4a32-7000-8000-000000000c11"
                                           :fact-id (fact-id f1) :support :source
                                           :detail (json-object "source_ref" "spec")))
         (snap (make-cluster-snapshot :cluster cluster
                                      :entities (list e1 e2)
                                      :facts (list f1 f2)
                                      :justifications (list j1)
                                      :schema-cards (list sc-a sc-b sc-h)
                                      :predicate-defs (list pd-a)))
         (jsonl (snapshot->jsonl-string snap))
         (reread (jsonl->snapshot jsonl))
         (trig (with-output-to-string (out) (snapshot->trig snap out))))
    (fiveam:is (string= jsonl (snapshot->jsonl-string reread)))
    (fiveam:is (eq t (entity-tombstoned-p (find (entity-qid e2) (snapshot-entities reread)
                                                :key #'entity-qid :test #'string=))))
    (fiveam:is (equal '("base-a" "base-b")
                      (schema-card-parent-type-slugs
                       (find "hybrid" (snapshot-schema-cards reread) :key #'schema-card-type-slug :test #'string=))))
    (fiveam:is (equal '("base-a" "base-b") (schema-card-parents sc-h)))
    (fiveam:is (search "tombstoned" trig))
    (fiveam:is (search "parentTypes" trig))
    ;; 2. Statice :reified-466 logical dump round-trip parser
    (let* ((statice-text (with-output-to-string (out)
                           (write-snapshot :statice snap out :profile :reified-466 :justifications :auto)))
           (parsed (statice-dump->snapshot statice-text)))
      (fiveam:is (string= cid (snapshot-cluster-id parsed)))
      (fiveam:is (= 2 (length (snapshot-entities parsed))))
      (fiveam:is (= 2 (length (snapshot-facts parsed))))
      (fiveam:is (= 3 (length (snapshot-schema-cards parsed))))
      (fiveam:is (= 1 (length (snapshot-predicate-defs parsed))))
      (let ((pf1 (find (fact-id f1) (snapshot-facts parsed) :key #'fact-id :test #'string=))
            (pf2 (find (fact-id f2) (snapshot-facts parsed) :key #'fact-id :test #'string=)))
        (fiveam:is (equal '(:literal 42 :integer) (fact-object pf1)))
        (fiveam:is (equal (make-entity-object (entity-qid e2)) (fact-object pf2))))))
  ;; 3. Joshua derivation S-expression parser
  (let* ((sexp ";; Derived facts from Joshua 237.3
                (:derived :subject \"alpha\" :predicate \"counters\" :object (:entity \"beta\")
                          :rule \"r-counter\" :antecedents (\"01a24a3d-4a32-7000-8000-000000000c01\")
                          :out-antecedents (\"01a24a3d-4a32-7000-8000-000000000c02\") :confidence 0.9)
                (:derived :subject \"wave-c-contract#alpha\" :predicate \"score\" :object 99
                          :rule \"r-score\" :antecedents (\"01a24a3d-4a32-7000-8000-000000000c01\"))")
         (records (parse-joshua-derivations sexp "wave-c-contract")))
    (fiveam:is (= 2 (length records)))
    (fiveam:is (string= "wave-c-contract#alpha" (getf (first records) :subject)))
    (fiveam:is (string= "counters" (getf (first records) :predicate)))
    (fiveam:is (equal (make-entity-object "wave-c-contract#beta") (getf (first records) :object)))
    (fiveam:is (string= "r-counter" (getf (first records) :rule)))
    (fiveam:is (equal '("01a24a3d-4a32-7000-8000-000000000c01") (getf (first records) :antecedents)))
    (fiveam:is (equal '("01a24a3d-4a32-7000-8000-000000000c02") (getf (first records) :out-antecedents)))
    (fiveam:is (= 0.9d0 (getf (first records) :confidence)))
    (fiveam:is (equal '(:literal 99 :integer) (getf (second records) :object))))
  ;; 4. Changeset :entity-tombstone and :entity-rename validation
  (let ((cs (make-changeset :cluster-id "hc" :expected-version 1)))
    (fiveam:is (eq :entity-tombstone (changeset-update cs :entity-tombstone :qid "hc#a" :tombstoned t)))
    (fiveam:is (eq :entity-rename (changeset-update cs :entity-rename
                                                    :old-qid "hc#a" :new-qid "hc#b"
                                                    :new-slug "b" :aliases '("a"))))
    (signals-validation ("tombstoned") (changeset-update cs :entity-tombstone :qid "hc#a" :tombstoned "yes"))
    (signals-validation ("new_slug") (changeset-update cs :entity-rename
                                                       :old-qid "hc#a" :new-qid "hc#b"
                                                       :new-slug "Bad Slug" :aliases '("a"))))
  ;; 5. Wave C tool schemas
  (fiveam:is (gw::write-tool-p "delete_entity"))
  (fiveam:is (gw::write-tool-p "rename_entity"))
  (fiveam:is (gw::write-tool-p "update_type"))
  (fiveam:is (input-valid-p "delete_entity" "{'cluster':'hc','qid':'pdp-11','on_references':'retract','reason':'obsolete','expected_version':1}"))
  (fiveam:is (not (input-valid-p "delete_entity" "{'cluster':'hc','qid':'pdp-11','on_references':'cascade'}")))
  (fiveam:is (input-valid-p "rename_entity" "{'cluster':'hc','old_slug':'pdp-11','new_slug':'pdp-11-70','expected_version':2}"))
  (fiveam:is (input-valid-p "update_type" "{'cluster':'hc','type':'cpu','parent_types':['hw','chip'],'expected_predicates':['word-size',{'slug':'clock-mhz','cardinality':'single','value_kind':'literal','literal_datatype':'integer'}],'remove_predicates':['old-pred'],'preview':true}"))
  (fiveam:is (input-valid-p "define_type" "{'cluster':'hc','type':'hybrid','parent_types':['a','b'],'expected_predicates':[{'slug':'p','cardinality':'multi','value_kind':'entity'}]}"))
  (fiveam:is (input-valid-p "import_cluster" "{'cluster':'hc','data':'(:derived ...)','format':'joshua-derivations'}"))
  (fiveam:is (input-valid-p "import_cluster" "{'cluster':'hc','jsonl':'(:DOMAIN ...)','format':'statice-dump','if_exists':'replace'}"))
  (fiveam:is (input-valid-p "list_all" "{'cluster':'hc','type':'cpu','include_tombstoned':true}"))
  (fiveam:is (input-valid-p "resolve_entity" "{'cluster':'hc','name':'pdp','include_tombstoned':true}"))
  (fiveam:is (input-valid-p "ask" "{'cluster':'hc','pattern':{},'include_tombstoned':true}"))
  (fiveam:is (input-valid-p "query" "{'cluster':'hc','clauses':[{'subject':'?x','predicate':'p','object':'?y'}],'include_tombstoned':true}")))

(fiveam:test phase1a-core-exporters-and-hygiene-regressions
  ;; 1. Joshua rule filter operators, meta_kind clause, absent-fact rule declaration, external cluster--slug import
  (let* ((cid "p1a-joshua")
         (cluster (make-cluster-instance :layer-kind :general :id cid :version 2
                                         :created-at "2026-12-09T20:00:00.000Z"))
         (e1 (make-entity :cluster-id cid :slug "sword" :canonical-name "Sword"
                          :type-slug "weapon" :meta-kind :concept))
         (f1 (make-instance 'fact :id "01a24a3d-4a32-7000-8000-000000000d01" :cluster-id cid
                                  :subject (entity-qid e1) :predicate "damage"
                                  :object (make-literal-object 10 :integer)
                                  :status :human-verified :source-ref "spec"))
         (r-filter (make-instance 'rule :cluster-id cid :name "filter-ops-rule"
                                        :direction :backward :importance 5
                                        :body (j "{'and':[{'meta_kind':{'var':'?x','meta_kind':'concept'}},
                                                          {'subject':'?x','predicate':'damage','object':'?d'},
                                                          {'filter':{'var':'?d','op':'=','value':10}},
                                                          {'filter':{'var':'?d','op':'<','value':20}},
                                                          {'filter':{'var':'?d','op':'<=','value':20}},
                                                          {'filter':{'var':'?d','op':'>','value':1}},
                                                          {'filter':{'var':'?d','op':'>=','value':1}},
                                                          {'filter':{'var':'?d','op':'!=','value':0}},
                                                          {'absent':{'subject':'?x','predicate':'cursed'}}]}")
                                        :head (j "{'subject':'?x','predicate':'strong','object':{'literal':true}}")
                                        :enabled-p t))
         (snap (make-cluster-snapshot :cluster cluster :entities (list e1)
                                      :facts (list f1) :rules (list r-filter)))
         (joshua (with-output-to-string (out) (write-snapshot :joshua snap out :mode :per-predicate)))
         (trig (with-output-to-string (out) (snapshot->trig snap out))))
    ;; Comparison filter ops preserved without mangling to (filter ...)
    (fiveam:is (not (search "(filter " joshua)))
    (fiveam:is (search "(= ?d 10)" joshua))
    (fiveam:is (search "(< ?d 20)" joshua))
    (fiveam:is (search "(<= ?d 20)" joshua))
    (fiveam:is (search "(> ?d 1)" joshua))
    (fiveam:is (search "(>= ?d 1)" joshua))
    (fiveam:is (search "(/= ?d 0)" joshua))
    ;; meta_kind clause & entity assertion use nh-meta-kind so typed entities match!
    (fiveam:is (search "(define-predicate nh-meta-kind (entity meta-kind)" joshua))
    (fiveam:is (search "[nh-meta-kind ?x concept]" joshua))
    (fiveam:is (search "(tell [nh-meta-kind sword concept] :justification :premise)" joshua))
    ;; absent-fact predicate declared when referenced by a rule even with zero absent facts!
    (fiveam:is (search "(define-predicate absent-fact (subject predicate)" joshua))
    (fiveam:is (search "[absent-fact ?x cursed]" joshua))
    ;; 2. :human-verified facts emit to main-graph in TriG / record-quads!
    (fiveam:is (fact-live-p f1))
    (fiveam:is (member :human-verified +live-fact-statuses+))
    (fiveam:is (some (lambda (q) (equal (first q) (main-graph cluster)))
                     (record-quads f1 cluster)))
    (fiveam:is (search (format nil "<~A>" (main-graph cluster)) trig))
    (fiveam:is (search "urn:cartulary:p:damage" trig)))
  ;; External cluster--slug symbols resolve to cluster#slug on derivation import
  (let ((records (parse-joshua-derivations
                  "(:derived :subject other-src--dragon :predicate counters :object ext-pack--shield
                             :rule r-ext :antecedents ())
                   (:derived :subject local-hero :predicate carries :object (:entity ext-pack--amulet)
                             :rule r-ext2 :antecedents ())"
                  "p1a-joshua")))
    (fiveam:is (= 2 (length records)))
    (fiveam:is (string= "other-src#dragon" (getf (first records) :subject)))
    (fiveam:is (equal (make-entity-object "ext-pack#shield") (getf (first records) :object)))
    (fiveam:is (string= "p1a-joshua#local-hero" (getf (second records) :subject)))
    (fiveam:is (equal (make-entity-object "ext-pack#amulet") (getf (second records) :object))))
  ;; 4. Input & changeset hygiene
  (let ((cs (make-changeset :cluster-id "hc" :expected-version 1)))
    (fiveam:is (eq :profile-active (changeset-update cs :profile-active
                                                     :profile-id "01a24a3d-4a32-7000-8000-000000000d10"
                                                     :active nil)))
    (signals-validation ("active")
      (changeset-update cs :profile-active
                        :profile-id "01a24a3d-4a32-7000-8000-000000000d10"
                        :active "yes")))
  ;; json->cluster guards non-object JSON with validation-error (not TYPE-ERROR)
  (signals-validation ("cluster") (json->record 'cluster "not-an-object"))
  (signals-validation ("cluster") (json->record 'cluster 42))
  ;; jsonl->snapshot handles CRLF and tab-only blank lines
  (let* ((cluster (make-cluster-instance :layer-kind :general :id "crlf-test" :version 1))
         (snap (make-cluster-snapshot :cluster cluster))
         (raw (snapshot->jsonl-string snap))
         (crlf (format nil "~A~C~C~C~C~C~%" raw #\Return #\Newline #\Tab #\Return #\Newline))
         (parsed (jsonl->snapshot crlf)))
    (fiveam:is (string= "crlf-test" (snapshot-cluster-id parsed))))
  ;; read-sexp-forms does not intern arbitrary unknown :keywords
  (let* ((unique-name "UNTRUSTED-SEXP-KW-SHOULD-NOT-INTERN-987654")
         (forms (read-sexp-forms (format nil "(:~A 123)" unique-name))))
    (fiveam:is (null (find-symbol unique-name :keyword)))
    (fiveam:is (equal (list (list (list :kw unique-name) 123)) forms)))
  ;; Strict boolean validation on record fields
  (signals-validation ("is_stub")
    (make-entity :cluster-id "hc" :slug "bad-bool" :stub-p "yes"))
  (signals-validation ("enabled")
    (make-instance 'rule :cluster-id "hc" :name "bad-rule"
                         :body (j "{'subject':'?x','predicate':'p','object':'?y'}")
                         :head (j "{'subject':'?x','predicate':'q','object':'?y'}")
                         :enabled-p "true")))

(defun eval-lisp-snapshot-text (text)
  "Read and evaluate all top-level forms in TEXT starting from CL-USER (testing in-package + eval)."
  (let ((*package* (find-package :cl-user))
        (last-value nil))
    (with-input-from-string (in text)
      (loop for form = (read in nil :eof)
            until (eq form :eof)
            do (setf last-value (eval form))))
    last-value))

(fiveam:test lisp-snapshot-export-eval-and-roundtrip
  ;; 1. lisp-hash-table helper constructs EQUAL hash-tables including nested alists & vectors
  (let ((ht (lisp-hash-table '(("a" . 1)
                               ("b" . "two")
                               ("flag" . nil)
                               ("nothing" . null)
                               ("nested" . (("x" . 10) ("y" . t)))
                               ("arr" . #((("k" . "v")) 42 nil))))))
    (fiveam:is (hash-table-p ht))
    (fiveam:is (eq 'equal (hash-table-test ht)))
    (fiveam:is (= 1 (gethash "a" ht)))
    (fiveam:is (equal "two" (gethash "b" ht)))
    (fiveam:is (null (gethash "flag" ht)))
    (fiveam:is (json-null-p (gethash "nothing" ht)))
    (fiveam:is (hash-table-p (gethash "nested" ht)))
    (fiveam:is (= 10 (gethash "x" (gethash "nested" ht))))
    (fiveam:is (eq t (gethash "y" (gethash "nested" ht))))
    (fiveam:is (vectorp (gethash "arr" ht)))
    (fiveam:is (hash-table-p (aref (gethash "arr" ht) 0)))
    (fiveam:is (equal "v" (gethash "k" (aref (gethash "arr" ht) 0))))
    (fiveam:is (= 42 (aref (gethash "arr" ht) 1)))
    (fiveam:is (null (aref (gethash "arr" ht) 2))))
  (let ((empty-ht (lisp-hash-table '())))
    (fiveam:is (hash-table-p empty-ht))
    (fiveam:is (zerop (hash-table-count empty-ht))))

  ;; 2. Full rich snapshot -> snapshot->lisp -> CL:EVAL & safe lisp->snapshot lossless round-trip
  (let* ((cid "lisp-rt")
         (ts "2026-12-11T16:00:00Z")
         (cluster (make-cluster-instance :layer-kind :source-catalog
                                         :id cid
                                         :description "Café — Lisp \"snapshot\"\\test"
                                         :prefix "lrt"
                                         :gate-status :draft
                                         :version 4
                                         :imported-cluster-ids '("base-core")
                                         :last-commit "01a24a3d-4a32-7000-8000-00000000e001"
                                         :created-at ts))
         (e1 (make-entity :cluster-id cid :slug "alpha" :canonical-name "Alpha — Café"
                          :aliases '("a1" "first")
                          :summary (format nil "Line 1~%Line 2 \"quoted\" \\slash")
                          :type-slug "widget" :meta-kind :concept
                          :created-by "author" :created-at ts))
         (e2 (make-entity :cluster-id cid :slug "beta" :canonical-name "Beta"
                          :type-slug "widget" :meta-kind :concept :stub-p t :created-at ts))
         (e3 (make-entity :cluster-id cid :slug "gamma" :canonical-name "Gamma"
                          :type-slug "widget" :meta-kind :concept :tombstoned-p t :created-at ts))
         (anc (make-instance 'source-anchor
                             :id "01a24a3d-4a32-7000-8000-00000000e010"
                             :cluster-id cid :anchor-key "sec:1" :kind :manual-section
                             :locator "manual#1" :title "Section 1 — Intro"
                             :coverage-status :cataloged))
         (f-ent (make-instance 'fact
                               :id "01a24a3d-4a32-7000-8000-00000000e020"
                               :cluster-id cid :subject (entity-qid e1) :predicate "links-to"
                               :object (make-entity-object (entity-qid e2))
                               :status :active :asserted-by "author" :source-ref "manual#1"
                               :anchor-ids (list (source-anchor-id anc))
                               :confidence 0.85d0 :created-at ts))
         (f-abs (make-instance 'fact
                               :id "01a24a3d-4a32-7000-8000-00000000e021"
                               :cluster-id cid :subject (entity-qid e1) :predicate "cursed"
                               :object (make-absent-object)
                               :status :human-verified :asserted-by "reviewer" :source-ref "manual#1"
                               :confidence 1 :created-at ts))
         (f-lit-int (make-instance 'fact
                                   :id "01a24a3d-4a32-7000-8000-00000000e022"
                                   :cluster-id cid :subject (entity-qid e1) :predicate "weight"
                                   :object (make-literal-object 42 :integer)
                                   :status :active :source-ref "manual#1" :confidence 1/2 :created-at ts))
         (f-lit-bool (make-instance 'fact
                                    :id "01a24a3d-4a32-7000-8000-00000000e023"
                                    :cluster-id cid :subject (entity-qid e1) :predicate "active-flag"
                                    :object (make-literal-object nil :boolean)
                                    :status :active :source-ref "manual#1" :confidence 1 :created-at ts))
         (f-lit-json (make-instance 'fact
                                    :id "01a24a3d-4a32-7000-8000-00000000e024"
                                    :cluster-id cid :subject (entity-qid e1) :predicate "meta-json"
                                    :object (make-literal-object (j "{'tags':['a','b'],'empty':{},'nil_val':null,'ok':true}") :json)
                                    :status :active :source-ref "manual#1" :confidence 1 :created-at ts))
         (f-ret (make-instance 'fact
                               :id "01a24a3d-4a32-7000-8000-00000000e025"
                               :cluster-id cid :subject (entity-qid e2) :predicate "links-to"
                               :object (make-entity-object (entity-qid e3))
                               :status :retracted :source-ref "manual#1"
                               :confidence 1 :created-at ts :retracted-at ts
                               :retraction-cause "01a24a3d-4a32-7000-8000-00000000e020"))
         (j1 (make-instance 'justification
                            :id "01a24a3d-4a32-7000-8000-00000000e030"
                            :fact-id (fact-id f-ent) :support :source
                            :detail (j "{'source_ref':'manual#1','asserted_by':'author','nested':{'score':3.5}}")
                            :created-at ts))
         (j2 (make-instance 'justification
                            :id "01a24a3d-4a32-7000-8000-00000000e031"
                            :fact-id (fact-id f-ret) :support :rule
                            :rule-name "r-disabled"
                            :antecedents (list (fact-id f-ent))
                            :out-antecedents (list (fact-id f-abs))
                            :detail (j "{'disabled':true}")
                            :created-at ts))
         (sc (make-instance 'schema-card
                            :cluster-id cid :type-slug "widget"
                            :parent-type-slug "thing"
                            :parent-type-slugs '("thing" "artifact")
                            :meta-kind :concept
                            :expected-predicates '("links-to" "weight")
                            :updated-at ts))
         (pd (make-instance 'predicate-def
                            :cluster-id cid :slug "weight"
                            :cardinality :single :value-kind :literal
                            :literal-datatype :integer
                            :domain-types '("widget")
                            :unique-p t :read-only-p t
                            :default-value 'null))
         (r-en (make-instance 'rule
                              :cluster-id cid :name "r-enabled"
                              :direction :backward :importance 5
                              :body (j "{'and':[{'subject':'?x','predicate':'links-to','object':'?y'},{'filter':{'var':'?w','op':'>=','value':1}}]}")
                              :head (j "{'subject':'?x','predicate':'connected','object':{'literal':true}}")
                              :enabled-p t :description "Active rule — Café"
                              :created-by "author" :created-at ts))
         (r-dis (make-instance 'rule
                               :cluster-id cid :name "r-disabled"
                               :direction :forward :importance 1
                               :body (j "[{'subject':'?x','predicate':'weight','object':'?w'}]")
                               :head (j "{'subject':'?x','predicate':'heavy','object':{'literal':true}}")
                               :enabled-p nil :created-by "author" :created-at ts))
         (cq (make-instance 'cq-resolution
                            :cluster-id cid :cq-code "CQ-1" :status :answered
                            :supporting-fact-ids (list (fact-id f-ent))
                            :source-anchor-keys '("sec:1") :rationale "Covered."
                            :updated-at ts))
         (snap (make-cluster-snapshot :cluster cluster
                                      :entities (list e1 e2 e3)
                                      :facts (list f-ent f-abs f-lit-int f-lit-bool f-lit-json f-ret)
                                      :justifications (list j1 j2)
                                      :schema-cards (list sc)
                                      :predicate-defs (list pd)
                                      :anchors (list anc)
                                      :cq-resolutions (list cq)
                                      :rules (list r-en r-dis)))
         (lisp-text (with-output-to-string (out) (write-snapshot :lisp snap out)))
         (lisp-text-2 (with-output-to-string (out) (snapshot->lisp snap out))))
    ;; Deterministic output & clean structure
    (fiveam:is (string= lisp-text lisp-text-2))
    (fiveam:is (search ";;;; Cartulary Lisp Snapshot" lisp-text))
    (fiveam:is (search ";;;; Cluster: lisp-rt (version 4, layer: source-catalog, scope: full)" lisp-text))
    (fiveam:is (search "(in-package #:cartulary.core)" lisp-text))
    (fiveam:is (search "(make-cluster-snapshot" lisp-text))
    (fiveam:is (search "(make-instance 'source-catalog-cluster" lisp-text))
    (fiveam:is (search ":object '(:entity \"lisp-rt#beta\")" lisp-text))
    (fiveam:is (search ":object '(:absent)" lisp-text))
    (fiveam:is (search ":object '(:literal 42 :integer)" lisp-text))
    (fiveam:is (search ":enabled-p nil" lisp-text))
    (fiveam:is (search "(lisp-hash-table" lisp-text))

    ;; Direct CL:EVAL reconstructs equivalent snapshot
    (let ((evaled (eval-lisp-snapshot-text lisp-text)))
      (fiveam:is (typep evaled 'cluster-snapshot))
      (fiveam:is (typep (snapshot-cluster evaled) 'source-catalog-cluster))
      (fiveam:is (string= (snapshot->jsonl-string snap) (snapshot->jsonl-string evaled)))
      ;; Rational confidence preserved in eval!
      (let ((ev-int-fact (find (fact-id f-lit-int) (snapshot-facts evaled) :key #'fact-id :test #'string=))
            (ev-dis-rule (find "r-disabled" (snapshot-rules evaled) :key #'rule-name :test #'string=))
            (ev-pdef (first (snapshot-predicate-defs evaled))))
        (fiveam:is (eql 1/2 (fact-confidence ev-int-fact)))
        (fiveam:is (null (rule-enabled-p ev-dis-rule)))
        (fiveam:is (json-null-p (predicate-def-default-value ev-pdef)))))

    ;; Safe non-eval lisp->snapshot reconstructs equivalent snapshot
    (let ((parsed (lisp->snapshot lisp-text)))
      (fiveam:is (typep parsed 'cluster-snapshot))
      (fiveam:is (typep (snapshot-cluster parsed) 'source-catalog-cluster))
      (fiveam:is (string= (snapshot->jsonl-string snap) (snapshot->jsonl-string parsed)))
      (let ((p-int-fact (find (fact-id f-lit-int) (snapshot-facts parsed) :key #'fact-id :test #'string=))
            (p-dis-rule (find "r-disabled" (snapshot-rules parsed) :key #'rule-name :test #'string=))
            (p-json-fact (find (fact-id f-lit-json) (snapshot-facts parsed) :key #'fact-id :test #'string=)))
        (fiveam:is (eql 1/2 (fact-confidence p-int-fact)))
        (fiveam:is (null (rule-enabled-p p-dis-rule)))
        (fiveam:is (hash-table-p (gethash "empty" (object-literal-value (fact-object p-json-fact)))))
        (fiveam:is (zerop (hash-table-count (gethash "empty" (object-literal-value (fact-object p-json-fact))))))
        (fiveam:is (json-null-p (gethash "nil_val" (object-literal-value (fact-object p-json-fact)))))))

    ;; :scope :schema keeps cluster, schema-cards, predicate-defs, rules, omits entities/facts/justifications/anchors
    (let* ((schema-text (with-output-to-string (out) (write-snapshot :lisp snap out :scope :schema)))
           (schema-eval (eval-lisp-snapshot-text schema-text))
           (schema-parsed (lisp->snapshot schema-text)))
      (fiveam:is (search "scope: schema" schema-text))
      (fiveam:is (not (search ":entities" schema-text)))
      (fiveam:is (not (search ":facts" schema-text)))
      (fiveam:is (not (search ":justifications" schema-text)))
      (fiveam:is (not (search ":anchors" schema-text)))
      (dolist (s (list schema-eval schema-parsed))
        (fiveam:is (null (snapshot-entities s)))
        (fiveam:is (null (snapshot-facts s)))
        (fiveam:is (null (snapshot-justifications s)))
        (fiveam:is (null (snapshot-anchors s)))
        (fiveam:is (= 1 (length (snapshot-schema-cards s))))
        (fiveam:is (= 1 (length (snapshot-predicate-defs s))))
        (fiveam:is (= 2 (length (snapshot-rules s))))))

    ;; :status :active, :justifications :false, :subgraph/:hops/:closed, :encoding :ascii-lossy
    (let* ((active-parsed (lisp->snapshot (with-output-to-string (out)
                                            (write-snapshot :lisp snap out :status :active))))
           (nojust-parsed (lisp->snapshot (with-output-to-string (out)
                                            (write-snapshot :lisp snap out :justifications :false))))
           (sub0-parsed (lisp->snapshot (with-output-to-string (out)
                                          (write-snapshot :lisp snap out :subgraph "alpha" :hops 0 :closed t))))
           (sub1-parsed (lisp->snapshot (with-output-to-string (out)
                                          (write-snapshot :lisp snap out :subgraph "alpha" :hops 1 :closed t))))
           (ascii-text (with-output-to-string (out)
                         (write-snapshot :lisp snap out :encoding :ascii-lossy))))
      (fiveam:is (= 5 (length (snapshot-facts active-parsed))))
      (fiveam:is (null (find (fact-id f-ret) (snapshot-facts active-parsed) :key #'fact-id :test #'string=)))
      (fiveam:is (null (snapshot-justifications nojust-parsed)))
      (fiveam:is (= 1 (length (snapshot-entities sub0-parsed))))
      (fiveam:is (= 4 (length (snapshot-facts sub0-parsed))))
      (fiveam:is (= 2 (length (snapshot-entities sub1-parsed))))
      (fiveam:is (every (lambda (c) (<= (char-code c) 127)) ascii-text))
      (fiveam:is (search "Cafe -- Lisp" ascii-text))
      (fiveam:is (typep (eval-lisp-snapshot-text ascii-text) 'cluster-snapshot))
      (fiveam:is (typep (lisp->snapshot ascii-text) 'cluster-snapshot))))

  ;; 3. Synthesis cluster with synthesis-profile (:weights with NIL weight, :active-p nil, empty {} design-axes)
  (let* ((s-cid "synth/lisp-rt@rev1")
         (s-cluster (make-cluster-instance :layer-kind :synthesis :id s-cid :version 1))
         (prof (make-instance 'synthesis-profile
                              :id "01a24a3d-4a32-7000-8000-00000000e090"
                              :synth-cluster-id s-cid :profile-name "p1"
                              :source-weights '(("source/a" . 0.7d0) ("source/b" . nil))
                              :design-axes (j "{'empty_axis':{},'axis_a':'v1'}")
                              :active-p nil))
         (s-snap (make-cluster-snapshot :cluster s-cluster :profiles (list prof)))
         (s-text (with-output-to-string (out) (snapshot->lisp s-snap out)))
         (s-eval (eval-lisp-snapshot-text s-text))
         (s-parsed (lisp->snapshot s-text)))
    (fiveam:is (search ":active-p nil" s-text))
    (fiveam:is (string= (snapshot->jsonl-string s-snap) (snapshot->jsonl-string s-eval)))
    (fiveam:is (string= (snapshot->jsonl-string s-snap) (snapshot->jsonl-string s-parsed)))
    (fiveam:is (null (synthesis-profile-active-p (first (snapshot-profiles s-eval)))))
    (fiveam:is (null (synthesis-profile-active-p (first (snapshot-profiles s-parsed))))))

  ;; 4. Security: lisp->snapshot rejects #., untrusted keywords don't intern, invalid classes/slots rejected
  (signals-validation ("data")
    (lisp->snapshot "(make-cluster-snapshot :cluster #.(error \"boom\"))"))
  (let ((bogus-kw "UNTRUSTED-LISP-SNAP-SLOT-998877"))
    (signals-validation ()
      (lisp->snapshot (format nil "(make-cluster-snapshot :cluster (make-instance 'general-cluster :id \"a\" :~A 1))"
                              bogus-kw)))
    (fiveam:is (null (find-symbol bogus-kw :keyword))))
  (signals-validation ("cluster")
    (lisp->snapshot "(make-cluster-snapshot :cluster (make-instance 'cluster :id \"a\"))"))
  (signals-validation ("data")
    (lisp->snapshot "(defun evil () 1)"))
  (signals-validation ("cluster")
    (lisp->snapshot "(make-cluster-snapshot :entities '())")))
