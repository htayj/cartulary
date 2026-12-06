(in-package #:cartulary.tests)

(fiveam:def-suite mini-mux-acceptance :in cartulary)
(fiveam:in-suite mini-mux-acceptance)

;;; The whole Stage 2 lifecycle (ACTION_PLAN §5 steps 1-9) over HTTP, on toy sources that
;;; reproduce each §8.1 failure mode deterministically.

(defparameter *mm-sources* '("mini-clim" "mini-emacs" "mini-stumpwm" "mini-herdr-core" "mini-common-term"))
(defparameter *mm-rev1* "synth/mini-mux@rev1")
(defparameter *mm-rev2* "synth/mini-mux@rev2")
(defparameter *mm-design* "design/mini-mux-v0")

(defvar *mm-kb*)
(defvar *mm-stale-ids* nil "Source entity → @rev2 derivation id, from reweight_synthesis_profile's work queues.")

(defun mm-fixture (name)
  (parse-json (alexandria:read-file-into-string
               (asdf:system-relative-pathname "cartulary/tests" (format nil "fixtures/mini-mux/~A.json" name)))))

(defun mm-with-synth (object revision)
  (parse-json (cl-ppcre:regex-replace-all "\\{synth\\}" (json-string object) revision)))

(defun mm-extend (object &rest keys-and-values)
  (let ((copy (json-object)))
    (maphash (lambda (key value) (setf (gethash key copy) value)) object)
    (loop for (key value) on keys-and-values by #'cddr do (setf (gethash key copy) value))
    copy))

(defun mm-only (object &rest keys)
  (let ((copy (json-object)))
    (dolist (key keys copy)
      (multiple-value-bind (value present) (gethash key object)
        (when present (setf (gethash key copy) value))))))

(defun mm-list (value) (coerce value 'list))

(defun mm-call (name arguments &key (mode "general") (agent "planner") (transport :mcp) condition (status 422))
  "Call tool NAME on MODE over TRANSPORT, check its output schema, and → the structured result.
With CONDITION, the call must fail with that condition (and, over REST, with STATUS)."
  (ecase transport
    (:mcp
     (let* ((reply (call-mcp name arguments :mode mode :agent agent))
            (result (gethash "result" reply))
            (content (gethash "structuredContent" result)))
       (fiveam:is (eq (not (null condition)) (gethash "isError" result :absent)) "~A: ~A" name (json-string content))
       (fiveam:is (equal (json-string content) (wire-path result "content" 0 "text")))
       (if condition
           (fiveam:is (equal condition (wire-path content "error" "condition")) "~A: ~A" name (json-string content))
           (fiveam:is (null (output-errors name content)) "~A: ~A" name (json-string content)))
       content))
    (:rest
     (let ((content (wire-request (format nil "/api/tools/~A?mode=~A" name mode)
                                  :body arguments :status (if condition status 200)
                                  :headers (list (cons "X-Cartulary-Agent" agent)))))
       (if condition
           (fiveam:is (equal condition (wire-path content "error" "condition")) "~A: ~A" name (json-string content))
           (fiveam:is (null (output-errors name content)) "~A: ~A" name (json-string content)))
       content))))

(defun mm-tool-names (mode)
  (map 'list (lambda (tool) (gethash "name" tool))
       (wire-path (wire-request (format nil "/mcp?mode=~A" mode) :body (rpc-request "tools/list")) "result" "tools")))

(defun mm-gaps (cluster &rest kinds)
  (mm-call "get_gaps" (if kinds
                          (json-object "cluster" cluster "kinds" (coerce kinds 'vector))
                          (json-object "cluster" cluster))
           :mode "general" :agent "reviewer"))

(defun mm-count (cluster kind)
  (or (gethash kind (gethash "counts" (mm-gaps cluster kind))) 0))

(defun mm-gate (cluster)
  (let ((entry (find cluster (mm-list (gethash "clusters" (mm-call "list_clusters" (json-object))))
                     :key (lambda (item) (gethash "id" item)) :test #'equal)))
    (and entry (gethash "gate_status" entry))))

(defun mm-cluster-version (cluster)
  (gethash "version" (find cluster (mm-list (gethash "clusters" (mm-call "list_clusters" (json-object))))
                           :key (lambda (item) (gethash "id" item)) :test #'equal)))

;;; Layer 1

(defun mm-catalog-gate (cluster status &rest counters)
  (let ((reply (mm-call "check_catalog_gate" (json-object "cluster" cluster) :mode "catalog" :agent "gatekeeper")))
    (fiveam:is (equal status (gethash "gate_status" reply)) "~A gate: ~A" cluster (json-string reply))
    (when counters
      (fiveam:is (equal counters (loop for key in '("uncataloged_anchors" "frontier_stubs"
                                                    "four_pillar_schema_gaps" "unanswered_competency_questions")
                                       collect (wire-path reply "counters" key)))
                 "~A counters: ~A" cluster (json-string reply)))
    reply))

(defun mm-catalog-source (source)
  "Create, seed and fully catalog SOURCE from its fixture until its gate is ready (4x0)."
  (let* ((fixture (mm-fixture source))
         (id (wire-path fixture "cluster" "id"))
         (anchors (wire-path fixture "anchors"))
         (fact-ids (make-hash-table :test 'equal)))
    (flet ((catalog (name arguments &rest options)
             (apply #'mm-call name (mm-extend arguments "cluster" id) :mode "catalog" options)))
      (let ((created (mm-call "create_cluster"
                              (json-object "id" id "layer_kind" "source-catalog"
                                           "description" (wire-path fixture "cluster" "description")
                                           "cq_packs" #("ui-multiplexer-core"))
                              :mode "catalog" :agent "cataloguer")))
        (fiveam:is (equal id (wire-path created "cluster" "id")))
        (fiveam:is (equal "source-catalog" (wire-path created "cluster" "layer_kind"))))
      (let ((seeded (catalog "seed_source_anchors" (json-object "anchors" anchors) :agent "seeder")))
        (fiveam:is (= (length anchors) (gethash "inserted" seeded))))
      (fiveam:is (= (length anchors) (mm-count id "uncataloged-anchor"))
                 "~A: every seeded anchor starts uncataloged" id)
      (mm-catalog-gate id "draft" (length anchors) 0 0 7)
      (loop for entity across (wire-path fixture "entities")
            for slug = (gethash "slug" entity)
            for result = (catalog "catalog_entity" entity :agent "cataloguer")
            do (fiveam:is (equal slug (wire-path result "entity" "slug")))
               (fiveam:is (zerop (length (gethash "missing_pillar_facets" result)))
                          "~A#~A lacks pillar facets ~A" id slug (json-string (gethash "missing_pillar_facets" result)))
               (setf (gethash slug fact-ids) (gethash "fact_ids" result)))
      (let ((scoped (wire-path fixture "out_of_scope")))
        (fiveam:is (= 1 (gethash "updated" (catalog "mark_anchor_out_of_scope" scoped :agent "reviewer")))))
      (let ((frontier (mm-call "get_frontier" (json-object "cluster" id) :mode "catalog")))
        (fiveam:is (zerop (gethash "total" frontier)) "~A has frontier stubs: ~A" id (json-string frontier)))
      (mm-catalog-gate id "draft" 0 0 0 7)
      (loop for question across (wire-path fixture "competency_questions")
            for code = (gethash "cq_code" question)
            do (if (gethash "support" question)
                   (let ((reply (catalog "resolve_competency_question"
                                         (json-object "cq_code" code
                                                      "supporting_fact_ids"
                                                      (coerce (remove-duplicates
                                                               (loop for slug across (gethash "support" question)
                                                                     append (mm-list (gethash slug fact-ids)))
                                                               :test #'equal)
                                                              'vector))
                                         :agent "assessor")))
                     (fiveam:is (equal "answered" (gethash "status" reply)) "~A ~A: ~A" id code (json-string reply)))
                   (let ((reply (catalog "resolve_competency_question"
                                         (json-object "cq_code" code
                                                      "not_supported_rationale" (gethash "not_supported" question)
                                                      "source_anchor_keys" (vector (wire-path fixture "cq_anchor")))
                                         :agent "assessor")))
                     (fiveam:is (equal "not-supported-in-source" (gethash "status" reply))))))
      (mm-catalog-gate id "ready" 0 0 0 0)
      (length (wire-path fixture "entities")))))

(defun mm-layer-separation-negatives ()
  (let ((id "mini-stumpwm")
        (anchors (vector "mini-stumpwm:manual/groups")))
    (mm-call "tell"
             (json-object "cluster" id "source_ref" "mini-stumpwm.texi#groups" "source_anchor_keys" anchors
                          "facts" (j "[{'subject':'group','predicate':'spike-plan','object':{'literal':'prototype'}}]"))
             :mode "catalog" :agent "cataloguer" :condition "forbidden-predicate")
    (mm-call "tell"
             (json-object "cluster" id "source_ref" "mini-stumpwm.texi#groups"
                          "facts" (j "[{'subject':'group','predicate':'root','object':{'literal':true}}]"))
             :mode "catalog" :agent "cataloguer" :condition "missing-source-anchor")
    (mm-call "tell"
             (json-object "cluster" id "source_ref" "mini-stumpwm.texi#groups" "source_anchor_keys" anchors
                          "facts" (j "[{'subject':'group','predicate':'structural-relations',
                                        'object':{'entity':'synth/mini-mux@rev1#group'}}]"))
             :mode "catalog" :agent "cataloguer" :condition "cross-layer-reference")
    (mm-call "tell"
             (json-object "cluster" id "source_ref" "mini-stumpwm.texi#groups" "source_anchor_keys" anchors
                          "facts" (j "[{'subject':'group','predicate':'structural-relations',
                                        'object':{'entity':'mini-emacs#frame'}}]"))
             :mode "catalog" :agent "cataloguer" :condition "cross-layer-reference")
    (let ((catalog (mm-tool-names "catalog")))
      (dolist (name '("record_alignment" "apply_derivation" "reweight_synthesis_profile" "diff_synthesis"))
        (fiveam:is (not (member name catalog :test #'equal)) "~A must not be a catalog tool" name))
      (dolist (name '("catalog_entity" "check_catalog_gate" "tell" "seed_source_anchors"))
        (fiveam:is (member name catalog :test #'equal))))
    (mm-catalog-gate id "ready" 0 0 0 0)))

;;; Layer 2: synthesis @rev1

(defvar *mm-derivation-ids*)

(defun mm-derive (spec revision &rest extra &key (transport :mcp) condition (status 422) &allow-other-keys)
  "Apply the derivation SPEC (a fixture row) to REVISION. EXTRA adds wire fields such as supersedes."
  (let ((arguments (mm-with-synth
                    (mm-only spec "operator" "source_entities" "rationale" "target" "targets" "connects" "by"
                             "until" "reason" "dropped_invariants" "added_invariants")
                    revision)))
    (setf (gethash "synth_cluster" arguments) revision)
    (loop for (key value) on extra by #'cddr
          unless (member key '(:transport :condition :status))
            do (setf (gethash (substitute #\_ #\- (string-downcase (symbol-name key))) arguments) value))
    (let ((result (mm-call "apply_derivation" arguments :mode "synthesize" :agent "planner" :transport transport
                                                         :condition condition :status status)))
      (when (and (not condition) (gethash "name" spec))
        (setf (gethash (gethash "name" spec) *mm-derivation-ids*) (gethash "derivation_id" result)))
      result)))

(defun mm-spec (&rest keys-and-values)
  (apply #'json-object keys-and-values))

(defun mm-finding-subjects (cluster kind)
  (mapcar (lambda (finding) (mm-list (gethash "subjects" finding)))
          (mm-list (gethash "findings" (mm-gaps cluster kind)))))

(defun mm-conflict-families (cluster)
  (mapcar (lambda (finding) (wire-path finding "detail" "family"))
          (mm-list (gethash "findings" (mm-gaps cluster "invariant-conflict")))))

(defun mm-derived-from (cluster slug)
  (mapcar (lambda (fact) (wire-path fact "object" "entity"))
          (mm-list (gethash "facts" (mm-call "ask" (json-object "cluster" cluster
                                                                "pattern" (json-object "subject" slug "predicate" "derived-from"))
                                             :agent "reviewer")))))

(defun mm-synthesis-rev1 (synthesis)
  (let* ((rev1 *mm-rev1*)
         (profile (gethash "profile" (gethash "synthesis" synthesis)))
         (spec (gethash "synthesis" synthesis))
         (created (mm-call "create_cluster"
                           (json-object "id" (gethash "id" spec) "layer_kind" "synthesis"
                                        "description" (gethash "description" spec)
                                        "imports" (gethash "imports" spec) "profile" profile)
                           :mode "synthesize" :agent "planner" :transport :rest)))
    (fiveam:is (equal rev1 (wire-path created "cluster" "id")))
    (fiveam:is (equal "draft" (mm-gate rev1)))
    (fiveam:is (= 3 (mm-count rev1 "unaligned-homonym")))
    (fiveam:is (= 61 (mm-count rev1 "unaccounted-source-entity")) "every imported entity starts unaccounted")
    (fiveam:is (equal '(("mini-clim#application-frame" "mini-emacs#frame")
                        ("mini-clim#application-frame" "mini-stumpwm#tile-frame")
                        ("mini-emacs#frame" "mini-stumpwm#tile-frame"))
                      (sort (mm-finding-subjects rev1 "unaligned-homonym") #'string< :key #'first)))
    (loop for alignment across (gethash "homonym_alignments" synthesis)
          for remaining in '(2 1 0)
          for result = (mm-call "record_alignment" (mm-extend alignment "synth_cluster" rev1)
                                :mode "synthesize" :agent "aligner")
          do (fiveam:is (= 1 (gethash "cleared_findings" result)))
             (fiveam:is (= remaining (gethash "remaining_unaligned_homonyms" result))))
    (let ((distinguished (find "mini-emacs#live-window" (gethash "analog_alignments" synthesis)
                               :key (lambda (alignment) (gethash "right" alignment)) :test #'equal)))
      (fiveam:is (equalp #("mini-emacs#inv-multi-view" "mini-stumpwm#inv-exclusive-window")
                        (gethash "distinguishing_invariants" distinguished))))
    (loop for alignment across (gethash "analog_alignments" synthesis)
          for result = (mm-call "record_alignment" (mm-extend alignment "synth_cluster" rev1)
                                :mode "synthesize" :agent "aligner")
          do (fiveam:is (zerop (gethash "cleared_findings" result)))
             (fiveam:is (zerop (gethash "remaining_unaligned_homonyms" result))))
    (let ((derivations (mm-list (gethash "rev1_derivations" synthesis))) (last-result nil))
      (dolist (derivation derivations)
        (let ((result (mm-derive derivation rev1))
              (expected (gethash "expect_conflict_family" derivation)))
          (setf last-result result)
          (cond (expected
                 (fiveam:is (equal (list expected) (mapcar (lambda (finding) (wire-path finding "detail" "family"))
                                                           (mm-list (gethash "active_invariant_conflicts" result)))))
                 (fiveam:is (equal '(("mini-emacs#inv-multi-view" "mini-herdr-core#inv-single-winsize"))
                                   (mm-finding-subjects rev1 "invariant-conflict")))
                 (fiveam:is (equal "draft" (mm-gate rev1)) "an unresolved conflict blocks the gate"))
                ((gethash "resolves_conflict_family" derivation)
                 (fiveam:is (zerop (length (gethash "active_invariant_conflicts" result)))
                            "the bridge resolves the sharing x geometry conflict")
                 (fiveam:is (zerop (mm-count rev1 "invariant-conflict")))))
          (unless (eq derivation (car (last derivations)))
            (fiveam:is (equal "draft" (gethash "gate_status" result)) "~A: gate must stay draft" (gethash "name" derivation)))))
      (fiveam:is (null (mm-finding-subjects rev1 "unaccounted-source-entity")) "unaccounted: ~S"
                 (mm-finding-subjects rev1 "unaccounted-source-entity"))
      (fiveam:is (equal "ready" (gethash "gate_status" last-result)))
      (fiveam:is (every (lambda (count) (zerop count))
                        (loop for count being the hash-values of (gethash "unaccounted_by_source_counts" last-result)
                              collect count))))
    (fiveam:is (equal "ready" (mm-gate rev1)))
    (dolist (kind '("unaccounted-source-entity" "unaligned-homonym" "invariant-conflict" "stale-derivation"))
      (fiveam:is (zerop (mm-count rev1 kind)) "~A must be zero at rev1" kind))
    (fiveam:is (equal '("mini-stumpwm#group") (mm-derived-from rev1 "group")))
    (fiveam:is (equal '("mini-stumpwm#head") (mm-derived-from rev1 "head")))
    (fiveam:is (equal '("mini-stumpwm#frame-preference") (mm-derived-from rev1 "placement-rule")))))

;;; Layer 3: design/mini-mux-v0 imports @rev1

(defun mm-design (scenarios)
  (let ((created (mm-call "create_cluster"
                          (json-object "id" *mm-design* "layer_kind" "app-design" "description" "Mini multiplexer v0"
                                       "imports" (vector *mm-rev1*))
                          :mode "design" :agent "designer")))
    (fiveam:is (equalp (vector *mm-rev1*) (wire-path created "cluster" "imports"))))
  (flet ((tell (arguments &rest options)
           (apply #'mm-call "tell" (mm-extend arguments "cluster" *mm-design* "source_ref" "design:v0")
                  :mode "design" :agent "designer" options)))
    (tell (j "{'entities':[{'slug':'orphan-scenario','canonical_name':'Orphan'}],
               'facts':[{'subject':'orphan-scenario','predicate':'note','object':{'literal':'no trace'}}]}")
          :condition "untraceable-design-entity")
    (tell (j "{'entities':[{'slug':'source-scenario','canonical_name':'Source scenario'}],
               'facts':[{'subject':'source-scenario','predicate':'realizes','object':{'entity':'mini-stumpwm#group'}}]}")
          :condition "cross-layer-reference")
    (tell (json-object "entities" (map 'vector (lambda (scenario) (mm-only scenario "slug" "canonical_name")) scenarios)
                       "facts" (map 'vector
                                    (lambda (scenario)
                                      (json-object "subject" (gethash "slug" scenario) "predicate" "realizes"
                                                   "object" (json-object "entity" (mm-with-synth (gethash "realizes" scenario)
                                                                                                    *mm-rev1*))))
                                    scenarios))))
  (let ((realized (mm-call "ask" (json-object "cluster" *mm-design* "pattern" (json-object "predicate" "realizes"))
                           :mode "design" :agent "designer")))
    (fiveam:is (= 3 (gethash "total" realized)))
    (fiveam:is (equal '("synth/mini-mux@rev1#control-lease" "synth/mini-mux@rev1#group" "synth/mini-mux@rev1#input-encoder")
                      (sort (map 'list (lambda (fact) (wire-path fact "object" "entity")) (gethash "facts" realized))
                            #'string<))))
  (fiveam:is (equal "ready" (mm-gate *mm-rev1*))))

;;; Reweighting to @rev2

(defun mm-names (items key) (sort (mapcar (lambda (item) (gethash key item)) (mm-list items)) #'string<))

(defun mm-reweight (synthesis)
  (let* ((design-version (mm-cluster-version *mm-design*))
         (result (mm-call "reweight_synthesis_profile"
                          (json-object "synth_cluster" *mm-rev1* "profile_name" "clim-emacs-lean"
                                       "source_weights" (gethash "lean_weights" (gethash "synthesis" synthesis)))
                          :mode "synthesize" :agent "reviewer" :transport :rest))
         (stale (gethash "stale_derivations_to_review" result))
         (candidates (gethash "high_weight_candidates_to_promote" result)))
    (setf *mm-stale-ids* (append (loop for item across stale
                                       collect (cons (elt (gethash "source_entities" item) 0) (gethash "derivation_id" item)))
                                 (loop for item across candidates
                                       collect (cons (gethash "source_entity" item) (gethash "derivation_id" item)))))
    (fiveam:is (equal *mm-rev2* (gethash "new_revision_id" result)))
    (let ((stale-sources (sort (loop for item across stale append (mm-list (gethash "source_entities" item)))
                               #'string<)))
      (fiveam:is (equal '("mini-stumpwm#frame-preference" "mini-stumpwm#group" "mini-stumpwm#head") stale-sources)
                 "the stumpwm borrows with heavier analogs are flagged: ~S" stale-sources))
    (flet ((counterparts (source)
             (mm-list (gethash "preferred_counterparts"
                               (find source stale :test #'equal
                                                  :key (lambda (item) (elt (gethash "source_entities" item) 0)))))))
      (fiveam:is (equal '("mini-emacs#window-configuration") (counterparts "mini-stumpwm#group")))
      (fiveam:is (equal '("mini-clim#sheet") (counterparts "mini-stumpwm#head")))
      (fiveam:is (equal '("mini-emacs#display-buffer-alist") (counterparts "mini-stumpwm#frame-preference"))))
    (fiveam:is (equal '("mini-clim#command-table" "mini-clim#sheet" "mini-emacs#display-buffer-alist"
                        "mini-emacs#major-mode")
                      (mm-names candidates "source_entity")))
    (loop for candidate across candidates
          do (fiveam:is (member (gethash "current_operator" candidate) '("subsumed" "defer" "drop") :test #'equal))
             (fiveam:is (eql 0 (search "mini-stumpwm#" (gethash "aligned_with" candidate)))))
    (fiveam:is (equal "ready" (mm-gate *mm-rev1*)) "the old revision keeps its gate")
    (fiveam:is (equal "stale-under-reweight" (mm-gate *mm-rev2*)))
    (let ((alignment (mm-extend (first (mm-list (gethash "homonym_alignments" synthesis))) "synth_cluster" *mm-rev1*)))
      (mm-call "record_alignment" alignment :mode "synthesize" :agent "aligner" :condition "revision-immutable")
      (mm-call "record_alignment" alignment :mode "synthesize" :agent "aligner" :transport :rest
                                            :condition "revision-immutable" :status 409))
    (mm-derive (first (mm-list (gethash "rev1_derivations" synthesis))) *mm-rev1* :condition "revision-immutable")
    (mm-call "reweight_synthesis_profile"
             (json-object "synth_cluster" *mm-rev1* "profile_name" "again"
                          "source_weights" (gethash "lean_weights" (gethash "synthesis" synthesis)))
             :mode "synthesize" :agent "reviewer" :condition "revision-immutable")
    (fiveam:is (equal (list *mm-rev1*) (mm-list (wire-path (find *mm-design* (mm-list (gethash "clusters" (mm-call "list_clusters" (json-object))))
                                                                  :key (lambda (item) (gethash "id" item)) :test #'equal)
                                                            "imports"))))
    (fiveam:is (= design-version (mm-cluster-version *mm-design*)) "the design pins @rev1 and is not rewritten")
    result))

;;; @rev2: the §8.1 #4 negatives

(defun mm-derivation-id (cluster source)
  "The live derivation of CLUSTER that disposes of SOURCE, as the reweight's work queues name it over the wire."
  (fiveam:is (equal *mm-rev2* cluster))
  (let ((id (cdr (assoc source *mm-stale-ids* :test #'equal))))
    (fiveam:is (stringp id) "the reweight names a live derivation for ~A" source)
    id))

(defun mm-phantom-and-freehand-negatives ()
  (let ((phantom (mm-spec "operator" "borrow" "source_entities" (vector "mini-emacs#major-mode-phantom")
                          "rationale" "There is no such entity."
                          "target" (j "{'slug':'major-mode-phantom','meta_kind':'concept','canonical_name':'Phantom'}"))))
    (mm-derive phantom *mm-rev2* :condition "phantom-import")
    (mm-derive phantom *mm-rev2* :transport :rest :condition "phantom-import" :status 422))
  (fiveam:is (not (member "tell" (mm-tool-names "synthesize") :test #'equal)))
  (let ((freehand (j "{'cluster':'synth/mini-mux@rev2','source_ref':'notes',
                       'facts':[{'subject':'buffer','predicate':'summary','object':{'literal':'a freehand noun'}}]}")))
    (let ((hidden (mm-call "tell" freehand :mode "synthesize" :transport :rest :condition "validation-error" :status 400)))
      (fiveam:is (search "Unknown tool" (wire-path hidden "error" "message"))))
    (mm-call "tell" freehand :mode "general" :transport :rest :condition "freehand-target-noun" :status 422)
    (mm-call "tell" freehand :mode "general" :condition "freehand-target-noun")))

;;; @rev2: promotions, the dispatch-order collision and silent omissions

(defun mm-promote-candidates ()
  (progn
    (mm-derive (mm-spec "name" "sheet" "operator" "borrow" "source_entities" #("mini-clim#sheet")
                        "rationale" "Sheets are the geometry hierarchy of a layout."
                        "target" (j "{'slug':'sheet','meta_kind':'concept','canonical_name':'Sheet'}"))
               *mm-rev2* :supersedes (mm-derivation-id *mm-rev2* "mini-clim#sheet") :transport :rest)
    (mm-derive (mm-spec "name" "display-rules" "operator" "borrow" "source_entities" #("mini-emacs#display-buffer-alist")
                        "rationale" "Display rules route content to containers."
                        "target" (j "{'slug':'display-rules','meta_kind':'concept','canonical_name':'Display rules'}"))
               *mm-rev2* :supersedes (mm-derivation-id *mm-rev2* "mini-emacs#display-buffer-alist") :transport :rest)))

(defun mm-suggested-dispatch-merge (rev)
  "suggest_merge reports the three pairwise dispatch-order findings as one merge decision."
  (let* ((suggested (mm-call "suggest_merge" (json-object "synth_cluster" rev) :mode "design" :agent "designer"))
         (component (wire-path suggested "components" 0))
         (skeleton (gethash "skeleton" component))
         (invariants '("mini-clim#inv-command-dispatch" "mini-common-term#inv-encoder-dispatch"
                       "mini-emacs#inv-mode-dispatch")))
    (fiveam:is (equal (json-string suggested)
                      (json-string (mm-call "suggest_merge" (json-object "synth_cluster" rev)
                                            :mode "synthesize" :transport :rest))))
    (fiveam:is (= 3 (gethash "open_conflict_count" suggested)))
    (fiveam:is (= 1 (length (gethash "components" suggested))) "one decision instead of three findings")
    (fiveam:is (equal invariants (mm-list (gethash "invariants" component))))
    (fiveam:is (= 3 (gethash "conflict_count" component)))
    (fiveam:is (equal '("dispatch-order") (mm-list (gethash "families" component))))
    (fiveam:is (equal "merge" (gethash "suggested_operator" component)))
    (fiveam:is (null (set-difference '("mini-clim#command-table" "mini-emacs#major-mode")
                                     (mm-list (gethash "source_entities" component)) :test #'equal)))
    (fiveam:is (equal invariants (mm-list (wire-path skeleton "added_invariants" 0 "resolves"))))
    (fiveam:is (null (instance-errors skeleton (gw::tool-input-schema (gw::find-tool "apply_derivation") :synthesize)))
               "the skeleton is a valid apply_derivation request")))

(defun mm-dispatch-order-collision ()
  (let ((rev *mm-rev2*))
    (fiveam:is (zerop (mm-count rev "invariant-conflict")))
    (mm-derive (mm-spec "name" "major-mode" "operator" "borrow" "source_entities" #("mini-emacs#major-mode")
                        "rationale" "Modes own the local keymap."
                        "target" (j "{'slug':'major-mode','meta_kind':'concept','canonical_name':'Major mode'}"))
               rev :supersedes (mm-derivation-id rev "mini-emacs#major-mode"))
    (fiveam:is (equal '("dispatch-order") (mm-conflict-families rev)) "the mode collides with the encoder")
    (let ((table (mm-derive (mm-spec "name" "command-table" "operator" "borrow" "source_entities" #("mini-clim#command-table")
                                     "rationale" "Command tables map gestures to commands."
                                     "target" (j "{'slug':'command-table','meta_kind':'concept','canonical_name':'Command table'}"))
                            rev :supersedes (mm-derivation-id rev "mini-clim#command-table"))))
      (fiveam:is (equal '("dispatch-order" "dispatch-order" "dispatch-order") (mm-conflict-families rev))
                 "table, mode and encoder collide pairwise")
      (fiveam:is (= 3 (length (gethash "active_invariant_conflicts" table))))
      (fiveam:is (not (equal "ready" (mm-gate rev))))
      (fiveam:is (equal '(("mini-clim#inv-command-dispatch" "mini-common-term#inv-encoder-dispatch")
                          ("mini-clim#inv-command-dispatch" "mini-emacs#inv-mode-dispatch")
                          ("mini-common-term#inv-encoder-dispatch" "mini-emacs#inv-mode-dispatch"))
                        (sort (mm-finding-subjects rev "invariant-conflict") #'string< :key #'first)))
      (mm-suggested-dispatch-merge rev)
      (let ((merge (mm-derive (mm-spec "name" "dispatch-merge" "operator" "merge"
                                       "source_entities" #("mini-clim#command-table" "mini-emacs#major-mode")
                                       "rationale" "One precedence: encoder, then mode, then table."
                                       "target" (j "{'slug':'command-table','meta_kind':'concept','canonical_name':'Command table'}")
                                       "added_invariants"
                                       (j "[{'slug':'inv-dispatch-precedence','invariant_family':'dispatch-order',
                                             'statement':'Literal prefix bypass, then encoder, then mode, then table.',
                                             'applies_to':['command-table'],
                                             'resolves':['mini-clim#inv-command-dispatch','mini-emacs#inv-mode-dispatch',
                                                         'mini-common-term#inv-encoder-dispatch']}]"))
                              rev :supersedes (gethash "derivation_id" table))))
        (fiveam:is (equal (list (make-qid rev "command-table") (make-qid rev "inv-dispatch-precedence"))
                          (mm-list (gethash "derived_entity_ids" merge))))
        (fiveam:is (zerop (length (gethash "active_invariant_conflicts" merge))))))
    (fiveam:is (zerop (mm-count rev "invariant-conflict")) "the merge's resolves axiom covers every pair")))

(defun mm-silent-omission ()
  (let* ((rev *mm-rev2*)
         (group-lineage (mm-derivation-id rev "mini-stumpwm#group"))
         (replacement (mm-derive (mm-spec "name" "wrong-replacement" "operator" "borrow"
                                          "source_entities" #("mini-clim#output-record")
                                          "rationale" "A CLIM concept stands in for the workspace."
                                          "target" (j "{'slug':'output-record','meta_kind':'concept','canonical_name':'Output record'}"))
                                 rev :supersedes group-lineage :transport :rest)))
    (let ((unaccounted (mapcar #'first (mm-finding-subjects rev "unaccounted-source-entity"))))
      (fiveam:is (member "mini-stumpwm#group" unaccounted :test #'equal) "~S" unaccounted)
      (fiveam:is (member "mini-stumpwm#group-frames" unaccounted :test #'equal)))
    (fiveam:is (< 0 (gethash "mini-stumpwm" (gethash "unaccounted_by_source_counts" replacement))))
    (fiveam:is (not (equal "ready" (mm-gate rev))))
    (mm-derive (mm-spec "name" "group-subsumed" "operator" "subsumed"
                        "source_entities" #("mini-stumpwm#group" "mini-stumpwm#group-frames")
                        "rationale" "A group is a saved layout." "by" #("{synth}#layout-snapshot"))
               rev :supersedes (gethash "derivation_id" replacement) :transport :rest)
    (fiveam:is (null (mm-finding-subjects rev "unaccounted-source-entity")) "~S" (mm-finding-subjects rev "unaccounted-source-entity"))
    (fiveam:is (not (equal "ready" (mm-gate rev))) "head and frame-preference still await review")
    (mm-derive (mm-spec "name" "head-deferred" "operator" "defer"
                        "source_entities" #("mini-stumpwm#head" "mini-stumpwm#inv-single-focus")
                        "rationale" "Heads matter once there is more than one monitor." "until" "multi-monitor")
               rev :supersedes (mm-derivation-id rev "mini-stumpwm#head") :transport :rest)
    (let ((last (mm-derive (mm-spec "name" "frame-preference-subsumed" "operator" "subsumed"
                                    "source_entities" #("mini-stumpwm#frame-preference" "mini-stumpwm#inv-first-match-rule")
                                    "rationale" "Display rules cover frame preferences."
                                    "by" #("{synth}#display-rules"))
                           rev :supersedes (mm-derivation-id rev "mini-stumpwm#frame-preference") :transport :rest)))
      (fiveam:is (equal "ready" (gethash "gate_status" last))))
    (dolist (kind '("unaccounted-source-entity" "unaligned-homonym" "invariant-conflict" "stale-derivation"
                    "dangling-disposition-target"))
      (fiveam:is (zerop (mm-count rev kind)) "~A must be zero at rev2" kind))
    (fiveam:is (equal "ready" (mm-gate rev)))))

;;; diff_synthesis(@rev1, @rev2) over ?mode=design

(defun mm-diff-bytes (arguments)
  (let ((request (json-string (rpc-request "tools/call" (json-object "name" "diff_synthesis" "arguments" arguments)))))
    (dex:post (concatenate 'string *wire-url* "/mcp?mode=design")
              :content request :headers '(("Content-Type" . "application/json"))
              :proxy nil :keep-alive nil :force-binary t)))

(defun mm-row (rows key value)
  (find value (mm-list rows) :key (lambda (row) (gethash key row)) :test #'equal))

(defun mm-close-p (expected actual) (< (abs (- expected actual)) 1d-9))

(defun mm-diff ()
  (let* ((arguments (json-object "rev_a" *mm-rev1* "rev_b" *mm-rev2*))
         (design-version (mm-cluster-version *mm-design*))
         (bytes (mm-diff-bytes arguments)))
    (fiveam:is (equalp bytes (mm-diff-bytes arguments)) "Identical diff requests must return byte-identical JSON.")
    (let* ((reply (parse-json (babel:octets-to-string bytes :encoding :utf-8)))
           (diff (wire-path reply "result" "structuredContent")))
      (fiveam:is (null (gethash "isError" (gethash "result" reply) :absent)) "~A" (json-string diff))
      (fiveam:is (null (output-errors "diff_synthesis" diff)) "~S" (output-errors "diff_synthesis" diff))
      (fiveam:is (equal (json-string diff) (wire-path reply "result" "content" 0 "text")))
      (fiveam:is (equal (json-string diff)
                        (json-string (mm-call "diff_synthesis" arguments :mode "design" :agent "designer" :transport :rest)))
                 "both transports return the same diff")
      (fiveam:is (equal (json-string diff)
                        (json-string (mm-call "diff_synthesis" arguments :mode "synthesize" :agent "reviewer"))))
      (let ((unaccounted (gethash "unaccounted" diff)))
        (fiveam:is (zerop (gethash "rev_a" unaccounted)))
        (fiveam:is (zerop (gethash "rev_b" unaccounted)))
        (fiveam:is (zerop (length (gethash "rev_b_list" unaccounted)))))
      (let ((delta (gethash "profile_delta" diff)))
        (fiveam:is (equal '("mini-clim" "mini-emacs" "mini-stumpwm") (sort (alexandria:hash-table-keys delta) #'string<)))
        (fiveam:is (mm-close-p 0.33d0 (wire-path delta "mini-stumpwm" 0)))
        (fiveam:is (mm-close-p 0.10d0 (wire-path delta "mini-stumpwm" 1)))
        (fiveam:is (mm-close-p 0.34d0 (wire-path delta "mini-clim" 0)))
        (fiveam:is (mm-close-p 0.45d0 (wire-path delta "mini-clim" 1)))
        (fiveam:is (mm-close-p 0.45d0 (wire-path delta "mini-emacs" 1))))
      (let ((promoted (gethash "promoted" diff)))
        (dolist (source '("mini-clim#sheet" "mini-clim#command-table" "mini-emacs#major-mode" "mini-emacs#display-buffer-alist"))
          (let ((row (mm-row promoted "source_entity" source)))
            (fiveam:is (and row (member (gethash "from_operator" row) '("subsumed" "defer" "drop") :test #'equal))
                       "~A is promoted from a disposition" source)
            (fiveam:is (and row (plusp (length (gethash "target_entities" row)))))))
        (fiveam:is (equal '("mini-clim#command-table" "mini-clim#sheet" "mini-emacs#display-buffer-alist" "mini-emacs#major-mode")
                          (mm-names promoted "source_entity"))))
      (let ((demoted (gethash "demoted" diff)))
        (flet ((check (source operator)
                 (let ((row (mm-row demoted "source_entity" source)))
                   (fiveam:is (and row (equal "borrow" (gethash "from_operator" row))) "~A was a borrow" source)
                   (fiveam:is (and row (equal operator (gethash "to_operator" row))) "~A is explicitly ~A" source operator)
                   row)))
          (let ((group (check "mini-stumpwm#group" "subsumed"))
                (placement (check "mini-stumpwm#frame-preference" "subsumed")))
            (fiveam:is (equalp (vector (make-qid *mm-rev2* "layout-snapshot")) (gethash "by" group)))
            (fiveam:is (equalp (vector (make-qid *mm-rev2* "display-rules")) (gethash "by" placement))))
          (check "mini-stumpwm#head" "defer")))
      (let ((conflicts (gethash "conflicts" diff)))
        (let* ((resolved (mm-list (gethash "resolved" conflicts)))
               (dispatch (remove "dispatch-order" resolved :key (lambda (row) (gethash "family" row)) :test-not #'equal)))
          (fiveam:is (every (lambda (row) (stringp (gethash "resolution" row))) resolved)
                     "a resolved conflict names its resolving axiom")
          (fiveam:is (<= 3 (length dispatch)))
          (fiveam:is (every (lambda (row) (equal (make-qid *mm-rev2* "inv-dispatch-precedence") (gethash "resolution" row)))
                            dispatch))
          (fiveam:is (equal '(("mini-clim#inv-command-dispatch" "mini-common-term#inv-encoder-dispatch")
                              ("mini-clim#inv-command-dispatch" "mini-emacs#inv-mode-dispatch")
                              ("mini-common-term#inv-encoder-dispatch" "mini-emacs#inv-mode-dispatch"))
                            (sort (loop for row in dispatch
                                        for invariants = (mm-list (gethash "invariants" row))
                                        unless (find-if (lambda (qid) (search "inv-dispatch-precedence" qid)) invariants)
                                          collect invariants)
                                  #'string< :key #'first)))
          (fiveam:is (find "cardinality-sharing" resolved :key (lambda (row) (gethash "family" row)) :test #'equal)
                     "the bridge's resolution of sharing x geometry carries over")
          (let ((newly (mm-list (gethash "newly_resolved" conflicts)))
                (carried (mm-list (gethash "carried" conflicts))))
            (fiveam:is (= (length resolved) (+ (length newly) (length carried))))
            (fiveam:is (equalp dispatch newly) "every dispatch-order resolution is new in rev2")
            (fiveam:is (and carried (every (lambda (row) (equal "cardinality-sharing" (gethash "family" row))) carried))
                       "rev1's sharing x geometry resolutions are carried")))
        (fiveam:is (zerop (length (gethash "still_open" conflicts))))
        (fiveam:is (zerop (length (gethash "introduced" conflicts)))))
      (fiveam:is (equal '(("mini-clim#inv-command-dispatch" "defer" "inherited")
                          ("mini-clim#inv-sheet-tree" "defer" "inherited")
                          ("mini-clim#sheet-parent" "defer" "inherited")
                          ("mini-emacs#inv-first-match" "subsumed" "inherited")
                          ("mini-emacs#inv-mode-dispatch" "defer" "inherited")
                          ("mini-stumpwm#group-frames" "inherited" "subsumed")
                          ("mini-stumpwm#inv-first-match-rule" "inherited" "subsumed")
                          ("mini-stumpwm#inv-single-focus" "inherited" "defer"))
                        (map 'list (lambda (row) (list (gethash "source_entity" row) (gethash "from_operator" row)
                                                       (gethash "to_operator" row)))
                             (gethash "operator_changed" diff)))
                 "invariants and relations carried by inheritance read inherited, never null")
      (let ((invariants (gethash "invariants" diff)))
        (fiveam:is (plusp (gethash "unchanged_count" invariants)))
        (fiveam:is (member (make-qid *mm-rev2* "inv-dispatch-precedence") (mm-list (gethash "added" invariants)) :test #'equal))
        (fiveam:is (null (set-difference '("mini-stumpwm#inv-single-focus" "mini-stumpwm#inv-first-match-rule")
                                         (mm-list (gethash "dropped" invariants)) :test #'equal))
                   "the invariants the demoted borrows carried are traced as dropped"))
      (fiveam:is (null (set-difference (mapcar (lambda (slug) (make-qid *mm-rev1* slug)) '("group" "head" "placement-rule"))
                                       (mm-list (gethash "removed_targets" diff)) :test #'equal)))
      (fiveam:is (null (set-difference (mapcar (lambda (slug) (make-qid *mm-rev2* slug))
                                               '("sheet" "display-rules" "major-mode" "command-table"))
                                       (mm-list (gethash "added_targets" diff)) :test #'equal)))
      (let ((impacted (gethash "impacted_design_entities" diff)))
        (fiveam:is (equal (list (list *mm-design* (format nil "~A#workspace-switch" *mm-design*) "realizes"
                                      (make-qid *mm-rev1* "group") "active"))
                          (map 'list (lambda (row) (loop for key in '("cluster" "entity" "via" "target" "status")
                                                         collect (gethash key row)))
                               impacted))
                   "only the scenario on the StumpWM-derived group is impacted: ~A" (json-string impacted))))
    (fiveam:is (= design-version (mm-cluster-version *mm-design*)) "design/mini-mux-v0 is unchanged")
    (fiveam:is (equal "ready" (mm-gate *mm-rev1*)))
    (fiveam:is (equal "ready" (mm-gate *mm-rev2*)))
    (let ((same (mm-call "diff_synthesis" (json-object "rev_a" *mm-rev2* "rev_b" *mm-rev2*) :mode "design" :agent "designer")))
      (fiveam:is (zerop (length (gethash "promoted" same))))
      (fiveam:is (zerop (length (gethash "demoted" same)))))))

(fiveam:test mini-mux-lifecycle
  (let* ((backend (backend-open (cartulary.memory:make-memory-backend)))
         (kb (engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver)))
         (*mm-derivation-ids* (make-hash-table :test 'equal))
         (*mm-stale-ids* nil)
         (*mm-kb* kb))
    (unwind-protect
         (let* ((server (gw:start-server :port 0 :context kb :backend backend))
                (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
           (unwind-protect
                (progn
                  (dolist (source *mm-sources*) (mm-catalog-source source))
                  (mm-layer-separation-negatives)
                  (let ((synthesis (mm-fixture "mini-mux-synthesis")))
                    (mm-synthesis-rev1 synthesis)
                    (mm-design (gethash "scenarios" synthesis))
                    (mm-reweight synthesis)
                    (mm-phantom-and-freehand-negatives)
                    (mm-promote-candidates)
                    (mm-dispatch-order-collision)
                    (mm-silent-omission)
                    (mm-diff)))
             (gw:stop-server server)))
      (backend-close backend))))
