(in-package #:cartulary.tests)

(fiveam:def-suite gateway-e2e :in cartulary)
(fiveam:in-suite gateway-e2e)

(defun call-with-e2e-clock-and-ids (server run)
  ;; Replay the same writes on independent stores. Control just the two
  ;; nondeterministic inputs in this acceptor's threads so even write responses,
  ;; fact references and event cursors can be compared without dropping fields.
  (let ((tick 0) (serial 0) (tag (gensym "E2E-")))
    (flet ((in-server-p () (and (boundp 'hunchentoot:*acceptor*) (eq server hunchentoot:*acceptor*))))
      (unwind-protect
           (progn
             (sb-int:encapsulate 'now-timestamp tag
               (lambda (original)
                 (if (in-server-p) (unix-ms->timestamp (+ 1800000000000 (incf tick))) (funcall original))))
             (sb-int:encapsulate 'make-uuid-v7 tag
               (lambda (original)
                 (if (in-server-p) (format nil "01a24a3d-4a32-7000-8000-~(~12,'0X~)" (incf serial))
                     (funcall original))))
             (funcall run))
        (sb-int:unencapsulate 'make-uuid-v7 tag)
        (sb-int:unencapsulate 'now-timestamp tag)))))

(defun e2e-tool (transport name args &key (actor "cataloguer") (status 200))
  (let ((response
          (ecase transport
            (:rest
             (wire-request (format nil "/api/tools/~A?mode=general" name)
                           :body args :status status
                           :headers (when actor (list (cons "X-Cartulary-Agent" actor)))))
            (:mcp
             (let* ((reply (call-mcp name args :agent actor))
                    (result (gethash "result" reply))
                    (content (gethash "structuredContent" result)))
               (fiveam:is (equal "test" (gethash "id" reply)))
               (fiveam:is (eq (/= status 200) (gethash "isError" result :absent)))
               (fiveam:is (equal (json-string content) (wire-path result "content" 0 "text")))
               content)))))
    (when (= status 200)
      (fiveam:is (null (output-errors name response)) "~A ~A output violates its schema: ~S"
                 transport name (output-errors name response)))
    response))

(defun baseline-session (transport)
  (let ((transcript nil)
        (cluster (j "{'cluster':'lab'}"))
        (create (j "{'id':'lab','description':'Hardware catalog','layer_kind':'general','prefix':'hw'}")))
    (flet ((tool (name args &rest options)
             (let ((object (apply #'e2e-tool transport name args options)))
               (push (list name (json-string object)) transcript)
               object)))
      (fiveam:is (equal "ok" (wire-path (wire-request "/healthz" :method :get) "status")))
      (fiveam:is (equal "ready" (wire-path (wire-request "/readyz" :method :get) "status")))
      (fiveam:is (equal "validation-error"
                        (wire-path (tool "create_cluster" create :actor nil :status 400) "error" "condition")))
      (fiveam:is (equalp #() (wire-path (tool "list_clusters" (json-object) :actor nil) "clusters")))
      (fiveam:is (= 1 (wire-path (tool "create_cluster" create) "cluster" "version")))
      (fiveam:is (equal "lab" (wire-path (tool "list_clusters" (j "{'layer_kind':'general'}")) "clusters" 0 "id")))

      (tool "define_type"
            (j "{'cluster':'lab','type':'device','expected_predicates':[
                  {'slug':'connects','cardinality':'single','value_kind':'entity'}]}"))
      (let ((type (tool "define_type"
                        (j "{'cluster':'lab','type':'switch','parent_type':'device','expected_predicates':[
                              {'slug':'speed','cardinality':'single','value_kind':'literal'}]}"))))
        (fiveam:is (equalp #("connects" "speed") (gethash "inherited_expected" type))))

      (let* ((told (tool "tell" (j "{'cluster':'lab','source_ref':'manual:7','confidence':0.75,
                   'entities':[{'slug':'bridge','canonical_name':'Network bridge','type':'switch','aliases':['SW1']}],
                   'facts':[{'subject':'bridge','predicate':'connects','object':{'entity':'port'}}]}")))
             (fact-id (wire-path told "fact_ids" 0))
             (by-id (json-object "cluster" "lab" "fact_id" fact-id)))
        (fiveam:is (valid-uuid-p fact-id))
        (fiveam:is (= 4 (gethash "cluster_version" told)))
        (fiveam:is (equalp #("lab#port") (gethash "frontier_stubs" told)))
        (fiveam:is (equalp #("speed") (wire-path told "missing_expected_facets" 0 "predicates")))

        (let ((frontier (tool "get_frontier" cluster))
              (gaps (tool "get_gaps" (j "{'cluster':'lab','target':'bridge','kinds':['missing-expected-facet']}"))))
          (fiveam:is (equal "lab#port" (wire-path frontier "stubs" 0 "qid")))
          (fiveam:is (equal fact-id (wire-path frontier "stubs" 0 "referenced_by" 0)))
          (fiveam:is (= 1 (wire-path gaps "counts" "missing-expected-facet")))
          (fiveam:is (equal "lab#bridge" (wire-path gaps "findings" 0 "subjects" 0))))
        (let ((resolved (tool "resolve_entity" (j "{'cluster':'lab','name':'sw1'}"))))
          (fiveam:is (equal "lab#bridge" (gethash "exact" resolved)))
          (fiveam:is (equal "lexical" (gethash "resolver" resolved))))
        (let ((near (tool "resolve_entity" (j "{'cluster':'lab','name':'Network bridg','type':'switch','limit':1}"))))
          (fiveam:is (json-null-p (gethash "exact" near)))
          (fiveam:is (equal "lab#bridge" (wire-path near "candidates" 0 "qid"))))
        (let ((entities (tool "list_all" (j "{'cluster':'lab','type':'device','only_incomplete':true}"))))
          (fiveam:is (equal "lab#bridge" (wire-path entities "entities" 0 "qid")))
          (fiveam:is (equalp #("speed") (wire-path entities "entities" 0 "missing_facets"))))
        (fiveam:is (zerop (wire-path
                           (tool "list_all" (j "{'cluster':'lab','type':'device','include_subtypes':false}"))
                           "total")))
        (let ((fact (wire-path (tool "ask" (j "{'cluster':'lab','pattern':{'subject':'bridge','predicate':'connects'}}"))
                               "facts" 0)))
          (fiveam:is (equal fact-id (gethash "id" fact)))
          (fiveam:is (equal "cataloguer" (gethash "asserted_by" fact)))
          (fiveam:is (equal "manual:7" (gethash "source_ref" fact)))
          (fiveam:is (= 0.75 (gethash "confidence" fact))))
        (let ((error (gethash "error" (tool "tell" (j "{'cluster':'lab','source_ref':'manual:8','on_conflict':'reject',
                         'facts':[{'subject':'bridge','predicate':'connects','object':{'entity':'other'}}]}")
                                           :status 409))))
          (fiveam:is (equal "single-valued-conflict" (gethash "condition" error)))
          (fiveam:is (= -32011 (gethash "code" error))))
        (fiveam:is (equal "active" (wire-path (tool "explain" by-id) "tree" "status")))
        (let ((untold (tool "untell" (json-object "cluster" "lab" "fact_id" fact-id "reason" "manual revised")
                            :actor "reviewer")))
          (fiveam:is (equal fact-id (gethash "retracted" untold)))
          (fiveam:is (= 5 (gethash "cluster_version" untold))))
        (fiveam:is (zerop (wire-path (tool "ask" (j "{'cluster':'lab','pattern':{}}")) "total")))
        (fiveam:is (equal fact-id (wire-path (tool "ask" (j "{'cluster':'lab','pattern':{},'include_retracted':true}"))
                                             "facts" 0 "id")))
        (let ((explanation (tool "explain" by-id)))
          (fiveam:is (equal "retracted" (wire-path explanation "fact" "status")))
          (fiveam:is (equal "retracted" (wire-path explanation "tree" "status")))
          (fiveam:is (equal fact-id (wire-path explanation "tree" "fact_id"))))
        (let* ((feed (tool "get_review_feed" cluster)) (events (gethash "events" feed))
               (last-event (elt events (1- (length events))))
               (cursor (gethash "next_since" feed)))
          (fiveam:is (equal "cluster-created" (wire-path events 0 "kind")))
          (fiveam:is (equal "cataloguer" (wire-path events 0 "actor")))
          (fiveam:is (equal "untell" (gethash "kind" last-event)))
          (fiveam:is (equal "reviewer" (gethash "actor" last-event)))
          (fiveam:is (equal cursor (gethash "created_at" last-event)))
          (fiveam:is (equal (json-string feed)
                            (json-string (wire-request "/api/review-feed?cluster=lab" :method :get))))
          (fiveam:is (equalp #() (wire-path
                                  (wire-request (format nil "/api/review-feed?cluster=lab&since=~A" (quri:url-encode cursor))
                                                :method :get)
                                  "events"))))
        (let* ((body (wire-request "/api/clusters/lab/export?format=jsonl" :method :get :type "application/x-ndjson"))
               (snapshot (jsonl->snapshot body))
               (fact (first (snapshot-facts snapshot))))
          (fiveam:is (equal "lab" (snapshot-cluster-id snapshot)))
          (fiveam:is (= 5 (snapshot-version snapshot)))
          (fiveam:is (equal fact-id (fact-id fact)))
          (fiveam:is (eq :retracted (fact-status fact)))
          (push (list "export" body) transcript))
        (let ((seeded (tool "seed_source_anchors"
                            (j "{'cluster':'lab','anchors':[{'anchor_key':'sym:bridge','kind':'package-symbol','locator':'net.lisp:1'},{'anchor_key':'sym:legacy','kind':'package-symbol','locator':'net.lisp:2'}]}")
                            :actor "seeder")))
          (fiveam:is (= 2 (gethash "inserted" seeded)))
          (fiveam:is (= 2 (gethash "total_uncataloged" seeded))))
        (let* ((told-abs (tool "tell"
                               (j "{'cluster':'lab','source_ref':'net.lisp:1','source_anchor_keys':['sym:bridge'],
                                    'facts':[{'subject':'bridge','predicate':'connects','object':{'absent':true}},
                                             {'subject':'bridge','predicate':'speed','object':{'absent':true}}]}")))
               (abs-connects-id (wire-path told-abs "fact_ids" 0)))
          (fiveam:is (null (coerce (gethash "missing_expected_facets" told-abs) 'list)))
          (fiveam:is (= 2 (wire-path (tool "ask" (j "{'cluster':'lab','pattern':{'subject':'bridge','object':{'absent':true}}}"))
                                     "total")))
          (let ((scoped (tool "mark_anchor_out_of_scope"
                              (j "{'cluster':'lab','anchor_keys':['sym:legacy'],'rationale':'Legacy hardware anchor excluded from lab scope.'}")
                              :actor "reviewer")))
            (fiveam:is (= 1 (gethash "updated" scoped)))
            (fiveam:is (zerop (gethash "remaining_uncataloged" scoped))))
          (fiveam:is (zerop (length (wire-path (tool "get_gaps" (j "{'cluster':'lab','kinds':['uncataloged-anchor']}"))
                                               "findings"))))
          ;; Exercise mutate (atomic untell + entity metadata update + fact assertion) and unjustify.
          (let* ((mutated (tool "mutate"
                                (json-object "cluster" "lab" "source_ref" "manual:9"
                                             "untells" (vector (json-object "fact_id" abs-connects-id
                                                                            "reason" "replacing absence with port"))
                                             "entities" (j "[{'slug':'bridge','summary':'Managed network bridge'}]")
                                             "facts" (j "[{'subject':'bridge','predicate':'connects','object':{'entity':'port'}}]")
                                             "on_conflict" "reject")))
                 (new-fid (wire-path mutated "fact_ids" 0))
                 (multi (tool "tell" (json-object "cluster" "lab" "source_ref" "manual:10"
                                                  "facts" (j "[{'subject':'bridge','predicate':'connects','object':{'entity':'port'}}]"))))
                 (explained (tool "explain" (json-object "cluster" "lab" "fact_id" new-fid)))
                 (alt-id (wire-path explained "tree" "alternatives" 0 "id")))
            (fiveam:is (equal new-fid (wire-path multi "fact_ids" 0)))
            (fiveam:is (valid-uuid-p alt-id))
            (let ((unjust (tool "unjustify" (json-object "cluster" "lab" "justification_id" alt-id
                                                         "reason" "secondary source superseded")
                                :actor "reviewer")))
              (fiveam:is (equal new-fid (gethash "fact_id" unjust)))
              (fiveam:is (equal "active" (gethash "fact_status" unjust)))
              (fiveam:is (= 1 (gethash "remaining_justifications" unjust))))
            ;; Exercise import_cluster tool over REST & MCP (clone lab -> lab-copy)
            (let* ((lab-jsonl (wire-request "/api/clusters/lab/export?format=jsonl"
                                            :method :get :type "application/x-ndjson"))
                   (imported (tool "import_cluster" (json-object "cluster" "lab-copy"
                                                                 "jsonl" lab-jsonl
                                                                 "if_exists" "error"))))
              (fiveam:is (equal "lab-copy" (wire-path imported "cluster" "id")))
              (fiveam:is (= 2 (wire-path imported "imported_counts" "entities"))))
            ;; Exercise Wave B tools (query, define_rule, list_rules, undefine_rule) over REST & MCP
            (let ((defined-rule
                    (tool "define_rule"
                          (j "{'cluster':'lab','name':'bridge-links','direction':'backward','importance':10,
                               'body':{'subject':'?a','predicate':'connects','object':'?b'},
                               'head':{'subject':'?a','predicate':'linked-to','object':'?b'}}")
                          :actor "author")))
              (fiveam:is (equal "bridge-links" (wire-path defined-rule "rule" "name")))
              (let ((listed (tool "list_rules" (j "{'cluster':'lab'}"))))
                (fiveam:is (= 1 (gethash "total" listed))))
              (let ((qres (tool "query"
                                (j "{'cluster':'lab','clauses':[{'subject':'?x','predicate':'linked-to','object':'?y'}],'include_proofs':true}"))))
                (fiveam:is (= 1 (gethash "total" qres)))
                (fiveam:is (equal "lab#bridge" (wire-path qres "bindings" 0 "?x")))
                (fiveam:is (equal "lab#port" (wire-path qres "bindings" 0 "?y"))))
              (let ((removed (tool "undefine_rule" (j "{'cluster':'lab','name':'bridge-links'}") :actor "author")))
                (fiveam:is (equal "bridge-links" (gethash "deleted" removed)))))
            ;; Exercise Wave C tools (update_type, rename_entity, delete_entity) on lab-copy over REST & MCP
            (let ((upd (tool "update_type"
                             (j "{'cluster':'lab-copy','type':'device','preview':true,
                                  'expected_predicates':[{'slug':'serial','cardinality':'single','value_kind':'literal'}]}")
                             :actor "author")))
              (fiveam:is (eq t (gethash "preview" upd)))
              (fiveam:is (eq nil (gethash "applied" upd))))
            (let ((ren (tool "rename_entity"
                             (j "{'cluster':'lab-copy','old_slug':'port','new_slug':'uplink-port'}")
                             :actor "author")))
              (fiveam:is (equal "lab-copy#uplink-port" (gethash "new_qid" ren))))
            (let ((del (tool "delete_entity"
                             (j "{'cluster':'lab-copy','qid':'uplink-port','on_references':'retract','reason':'retired'}")
                             :actor "author")))
              (fiveam:is (eq t (gethash "tombstoned" del))))))))
    (nreverse transcript)))

(defun run-baseline-session (transport)
  (with-memory-kb (kb :backend-var backend)
    (ecase transport
      ;; Exercise both the normal startup path and an isolated registry bound to a KB.
      (:rest (with-test-server (:server-var server :backend backend :kb kb)
               (call-with-e2e-clock-and-ids server (lambda () (baseline-session transport)))))
      (:mcp (with-test-server (:server-var server :backend backend
                               :registry (gw:register-baseline-handlers
                                          (gw:make-handler-registry) kb))
              (call-with-e2e-clock-and-ids server (lambda () (baseline-session transport))))))))

(fiveam:test baseline-tools-over-rest-and-mcp
  (let ((rest (run-baseline-session :rest)) (mcp (run-baseline-session :mcp)))
    (fiveam:is (null (set-difference (gw::tool-names-for-mode :general) (mapcar #'first rest)
                                     :test #'equal))
               "All general tools must be exercised.")
    (fiveam:is (= (length rest) (length mcp)))
    (loop for rest-step in rest for mcp-step in mcp do
      (fiveam:is (equal rest-step mcp-step) "Transport mismatch for ~A: ~S vs ~S"
                 (first rest-step) rest-step mcp-step))))

(defun catalog-mcp-tool (name args &key (actor "cataloguer") condition)
  (let* ((reply (call-mcp name args :mode "catalog" :agent actor))
         (result (gethash "result" reply))
         (content (gethash "structuredContent" result)))
    (fiveam:is (eq (not (null condition)) (gethash "isError" result :absent)))
    (fiveam:is (equal (json-string content) (wire-path result "content" 0 "text")))
    (if condition
        (progn
          (fiveam:is (equal condition (wire-path content "error" "condition")))
          (fiveam:is (= -32010 (wire-path content "error" "code"))))
        (fiveam:is (null (output-errors name content)) "~A output: ~A" name (json-string content)))
    content))

(defun run-catalog-mcp-workflow ()
  (let* ((id "source/key-dispatch")
         (cluster (json-object "cluster" id))
         (names (map 'list (lambda (tool) (gethash "name" tool))
                     (wire-path (wire-request "/mcp?mode=catalog" :body (rpc-request "tools/list"))
                                "result" "tools"))))
    (dolist (name '("seed_source_anchors" "catalog_entity" "mark_anchor_out_of_scope"
                    "resolve_competency_question" "check_catalog_gate"))
      (fiveam:is (member name names :test #'equal)))
    (dolist (name '("record_alignment" "apply_derivation" "reweight_synthesis_profile" "diff_synthesis"))
      (fiveam:is (not (member name names :test #'equal))))
    (flet ((entity (kind slug anchor facets &rest fields)
             (catalog-mcp-tool "catalog_entity"
                               (apply #'json-object "cluster" id "slug" slug "meta_kind" kind
                                      "facets" facets "source_anchor_keys" (vector anchor) fields)))
           (gate (status &rest counts)
             (let ((reply (catalog-mcp-tool "check_catalog_gate" cluster :actor "gatekeeper")))
               (fiveam:is (equal status (gethash "gate_status" reply)))
               (fiveam:is (equal counts
                                 (loop for key in '("uncataloged_anchors" "frontier_stubs"
                                                    "four_pillar_schema_gaps" "unanswered_competency_questions")
                                       collect (wire-path reply "counters" key))))
               (fiveam:is (eq (equal status "ready") (zerop (length (gethash "blocking_samples" reply))))))))
      (let ((created (catalog-mcp-tool "create_cluster"
                                       (json-object "id" id "layer_kind" "source-catalog"
                                                    "description" "Input dispatch manual excerpt"
                                                    "cq_packs" #("ui-multiplexer-core")))))
        (fiveam:is (equal "source-catalog" (wire-path created "cluster" "layer_kind"))))
      (let ((seeded (catalog-mcp-tool "seed_source_anchors"
                      (json-object "cluster" id "anchors"
                                   (map 'vector (lambda (key) (json-object "anchor_key" key "kind" "manual-section"
                                                                           "locator" (concatenate 'string "manual#" key)))
                                        '("windows" "dispatch" "packaging")))
                      :actor "seeder")))
        (fiveam:is (= 3 (gethash "inserted" seeded))))
      (gate "draft" 3 0 0 7)
      (catalog-mcp-tool "tell"
                        (json-object "cluster" id "source_ref" "manual#windows"
                                     "facts" (j "[{'subject':'pane','predicate':'root','object':{'literal':true}}]"))
                        :condition "missing-source-anchor")
      (catalog-mcp-tool "tell"
                        (json-object "cluster" id "source_ref" "manual#windows" "source_anchor_keys" #("windows")
                                     "facts" (j "[{'subject':'pane','predicate':'spike-plan','object':{'literal':'prototype'}}]"))
                        :condition "forbidden-predicate")
      (let ((pane (entity "concept" "pane" "windows"
                          (j "{'root':true,'identity-basis':'pane id','lifetime-owner':'window'}")
                          "canonical_name" "Pane" "aliases" #("input pane") "summary" "Receives input."
                          "relations" (j "[{'predicate':'structural-relations','target':'window'}]"))))
        (fiveam:is (equal "Pane" (wire-path pane "entity" "canonical_name")))
        (fiveam:is (equalp #("input pane") (wire-path pane "entity" "aliases")))
        (fiveam:is (equalp (vector (make-qid id "window")) (gethash "new_frontier_stubs" pane)))
        (fiveam:is (equalp #("state-facets") (gethash "missing_pillar_facets" pane))))
      (gate "draft" 2 1 2 7)
      (entity "concept" "window" "windows"
              (j "{'root':true,'identity-basis':'window id','lifetime-owner':'display',
                   'structural-relations':'pane','state-facets':'focus'}"))
      (entity "concept" "pane" "windows" (j "{'state-facets':'focus'}"))
      (let ((operation (entity "operation" "dispatch-key" "dispatch"
                               (j "{'typed-inputs':'pane','mutates':'window','preserves-invariants':'one-focus',
                                    'failure-or-edge-cases':'Ignore an unbound key.'}"))))
        (entity "invariant" "one-focus" "dispatch"
                (j "{'applies-to':['pane','window'],'invariant-family':'dispatch-order',
                     'statement':'Deliver a key to the focused pane.'}"))
        (gate "draft" 1 0 0 7)
        (let ((scoped (catalog-mcp-tool "mark_anchor_out_of_scope"
                        (json-object "cluster" id "anchor_keys" #("packaging")
                                     "rationale" "Packaging instructions do not describe input dispatch.")
                        :actor "reviewer")))
          (fiveam:is (= 1 (gethash "updated" scoped)))
          (fiveam:is (zerop (gethash "remaining_uncataloged" scoped))))
        (dolist (code '("CQ-SPACE" "CQ-OCCUPANCY" "CQ-VIEW-STATE" "CQ-TYPED-UI"
                        "CQ-PLACEMENT-HISTORY" "CQ-PROCESS-GEOMETRY"))
          (let ((reply (catalog-mcp-tool "resolve_competency_question"
                        (json-object "cluster" id "cq_code" code "source_anchor_keys" #("dispatch")
                                     "not_supported_rationale" "The excerpt documents only the key dispatch path.")
                        :actor "assessor")))
            (fiveam:is (equal "not-supported-in-source" (gethash "status" reply)))
            (fiveam:is (null (gethash "connected" reply)))))
        (gate "draft" 0 0 0 1)
        (let ((answer (catalog-mcp-tool "resolve_competency_question"
                        (json-object "cluster" id "cq_code" "CQ-INPUT"
                                     "supporting_fact_ids" (gethash "fact_ids" operation))
                        :actor "assessor")))
          (fiveam:is (equal "answered" (gethash "status" answer)))
          (fiveam:is (eq t (gethash "connected" answer)))
          (fiveam:is (equalp #() (gethash "missing_meta_kinds" answer)))))
      (gate "ready" 0 0 0 0)
      ;; With the questions resolved, isolate each other counter. A new anchor,
      ;; a frontier stub, and an incomplete pillar must each block readiness alone.
      (catalog-mcp-tool "seed_source_anchors"
                        (json-object "cluster" id "anchors"
                                     (j "[{'anchor_key':'appendix','kind':'manual-section','locator':'manual#appendix'}]"))
                        :actor "seeder")
      (gate "draft" 1 0 0 0)
      (catalog-mcp-tool "mark_anchor_out_of_scope"
                        (json-object "cluster" id "anchor_keys" #("appendix")
                                     "rationale" "This appendix contains only copyright notices.")
                        :actor "reviewer")
      (entity "concept" "pane" "windows" (j "{'structural-relations':'input-pane'}"))
      (gate "draft" 0 1 0 0)
      (entity "concept" "input-pane" "windows"
              (j "{'supertype':'pane','identity-basis':'pane id','lifetime-owner':'window',
                   'structural-relations':'window'}"))
      (gate "draft" 0 0 1 0)
      (entity "concept" "input-pane" "windows" (j "{'state-facets':'focus'}"))
      (gate "ready" 0 0 0 0)
      (let ((listed (catalog-mcp-tool "list_clusters" (json-object "layer_kind" "source-catalog"))))
        (fiveam:is (equal "ready" (wire-path listed "clusters" 0 "gate_status"))))
      (let ((events (wire-path (wire-request (format nil "/api/review-feed?cluster=~A" (quri:url-encode id))
                                             :method :get) "events")))
        (loop for (kind actor) in '(("anchors-seeded" "seeder") ("tell" "cataloguer") ("anchor-scoped" "reviewer")
                                    ("cq-resolved" "assessor") ("gate-changed" "gatekeeper"))
              for event = (find kind events :key (lambda (e) (gethash "kind" e)) :test #'equal)
              do (fiveam:is (and event (equal actor (gethash "actor" event))) "Actor for ~A" kind))))))

(fiveam:test catalog-tools-over-mcp
  (with-test-server ()
    (run-catalog-mcp-workflow)))

(fiveam:test synthesis-and-design-tool-visibility
  (with-wire-server ()
    (flet ((names (mode)
             (map 'list (lambda (tool) (gethash "name" tool))
                  (wire-path (wire-request (format nil "/mcp?mode=~A" mode)
                                           :body (rpc-request "tools/list"))
                             "result" "tools"))))
      (let ((synthesis (names "synthesize")) (design (names "design")))
        (dolist (write '("record_alignment" "apply_derivation" "reweight_synthesis_profile"))
          (fiveam:is (member write synthesis :test #'equal))
          (fiveam:is (not (member write design :test #'equal))))
        (fiveam:is (member "diff_synthesis" synthesis :test #'equal))
        (fiveam:is (member "diff_synthesis" design :test #'equal))
        (fiveam:is (member "tell" design :test #'equal))
        (fiveam:is (not (member "tell" synthesis :test #'equal)))
        (fiveam:is (not (member "define_type" synthesis :test #'equal)))
        (fiveam:is (member "define_type" design :test #'equal))
        (fiveam:is (member "suggest_merge" synthesis :test #'equal))
        (fiveam:is (member "suggest_merge" design :test #'equal))))))

(defun synthesis-mcp-tool (name arguments &key (mode "synthesize") (agent "planner") condition)
  (let* ((reply (call-mcp name arguments :mode mode :agent agent))
         (result (gethash "result" reply))
         (content (gethash "structuredContent" result)))
    (fiveam:is (eq (not (null condition)) (gethash "isError" result :absent)) "~A: ~A" name (json-string content))
    (if condition
        (fiveam:is (equal condition (wire-path content "error" "condition")))
        (fiveam:is (null (output-errors name content)) "~A: ~A" name (json-string content)))
    content))

(defun check-design-mcp-diff (rev1 rev2)
  (let ((request (json-string (rpc-request "tools/call"
                               (json-object "name" "diff_synthesis" "arguments"
                                            (json-object "rev_a" rev1 "rev_b" rev2))))))
    (flet ((fetch ()
             (dex:post (concatenate 'string *wire-url* "/mcp?mode=design")
                       :content request :headers '(("Content-Type" . "application/json"))
                       :proxy nil :keep-alive nil :force-binary t)))
      (let* ((bytes (fetch))
             (reply (parse-json (babel:octets-to-string bytes :encoding :utf-8)))
             (result (gethash "result" reply))
             (diff (gethash "structuredContent" result))
             (impacted (gethash "impacted_design_entities" diff)))
        (fiveam:is (equalp bytes (fetch)) "Identical MCP requests must return byte-identical JSON.")
        (fiveam:is (null (gethash "isError" result :absent)) "~A" (json-string diff))
        (fiveam:is (null (output-errors "diff_synthesis" diff)))
        (fiveam:is (equal (json-string diff) (wire-path result "content" 0 "text")))
        (fiveam:is (equalp #(0.8d0 0.2d0) (wire-path diff "profile_delta" "source/alpha")))
        (fiveam:is (equalp #(0.2d0 0.8d0) (wire-path diff "profile_delta" "source/beta")))
        (fiveam:is (equal "source/alpha#frame" (wire-path diff "demoted" 0 "source_entity")))
        (fiveam:is (= 1 (length impacted)))
        (fiveam:is (equal '("app/editor" "app/editor#viewport" "realizes" "synth/editor@rev1#frame" "active")
                          (loop for key in '("cluster" "entity" "via" "target" "status")
                                collect (wire-path impacted 0 key))))))))

(defun run-synthesis-mcp-workflow ()
  (let* ((created (synthesis-mcp-tool "create_cluster"
                    (j "{'id':'synth/editor','layer_kind':'synthesis','description':'Editor components',
                         'imports':['source/alpha','source/beta'],
                         'profile':{'name':'alpha-first','source_weights':{'source/alpha':0.8,'source/beta':0.2}}}")))
         (rev1 (wire-path created "cluster" "id"))
         (alignment (json-object "synth_cluster" rev1 "left" "source/alpha#frame" "right" "source/beta#frame"
                                 "alignment_rel" "partial-analog" "notes" "Both own a visible pane.")))
    (fiveam:is (equal "synth/editor@rev1" rev1))
    (let ((aligned (synthesis-mcp-tool "record_alignment" alignment :agent "aligner")))
      (fiveam:is (= 1 (gethash "cleared_findings" aligned)))
      (fiveam:is (zerop (gethash "remaining_unaligned_homonyms" aligned))))
    (flet ((derive (rev operator sources rationale &rest fields)
             (synthesis-mcp-tool "apply_derivation"
                                 (apply #'json-object "synth_cluster" rev "operator" operator
                                        "source_entities" sources "rationale" rationale fields))))
      (let ((borrow (derive rev1 "borrow" #("source/alpha#frame") "Use the alpha frame."
                            "target" (j "{'slug':'frame','canonical_name':'Editor frame','meta_kind':'concept'}"))))
        (fiveam:is (equalp #("synth/editor@rev1#frame") (gethash "derived_entity_ids" borrow)))
        (fiveam:is (equal "draft" (gethash "gate_status" borrow))))
      (let ((merge (derive rev1 "merge" #("source/alpha#commands" "source/beta#encoder") "Combine dispatch stages."
                           "target" (j "{'slug':'dispatch','canonical_name':'Dispatch','meta_kind':'concept'}")
                           "added_invariants"
                           (j "[{'slug':'dispatch-order','statement':'Encode before routing.',
                                 'invariant_family':'dispatch-order','applies_to':['dispatch'],
                                 'resolves':['source/alpha#route-order','source/beta#encode-order']}]"))))
        (fiveam:is (equalp #("synth/editor@rev1#dispatch" "synth/editor@rev1#dispatch-order")
                           (gethash "derived_entity_ids" merge)))
        (fiveam:is (equalp #() (gethash "active_invariant_conflicts" merge)))
        (fiveam:is (equal "draft" (gethash "gate_status" merge))))
      (let ((drop (derive rev1 "drop" #("source/beta#frame") "Alpha already supplies the frame."
                          "reason" "out-of-product-scope")))
        (fiveam:is (equal "ready" (gethash "gate_status" drop))))
      (let ((design (synthesis-mcp-tool "create_cluster"
                      (json-object "id" "app/editor" "layer_kind" "app-design" "description" "Editor interface"
                                   "imports" (vector rev1)) :mode "design" :agent "designer")))
        (fiveam:is (equalp (vector rev1) (wire-path design "cluster" "imports"))))
      (synthesis-mcp-tool "tell"
        (j "{'cluster':'app/editor','source_ref':'design:viewport',
             'entities':[{'slug':'viewport','canonical_name':'Viewport'},{'slug':'keyboard','canonical_name':'Keyboard'}],
             'facts':[{'subject':'viewport','predicate':'realizes','object':{'entity':'synth/editor@rev1#frame'}},
                      {'subject':'keyboard','predicate':'realizes','object':{'entity':'synth/editor@rev1#dispatch'}}]}")
        :mode "design" :agent "designer")
      (let* ((fork (synthesis-mcp-tool "reweight_synthesis_profile"
                     (json-object "synth_cluster" rev1 "profile_name" "beta-first"
                                  "source_weights" (j "{'source/alpha':0.2,'source/beta':0.8}")) :agent "reviewer"))
             (rev2 (gethash "new_revision_id" fork))
             (queue (gethash "stale_derivations_to_review" fork)))
        (fiveam:is (equal "synth/editor@rev2" rev2))
        (fiveam:is (= 1 (length queue)))
        (fiveam:is (equalp #("source/alpha#frame") (wire-path queue 0 "source_entities")))
        (synthesis-mcp-tool "record_alignment" alignment :condition "revision-immutable")
        (derive rev2 "drop" #("source/alpha#frame") "Remove the alpha frame under the revised profile."
                "reason" "out-of-product-scope" "supersedes" (wire-path queue 0 "derivation_id"))
        (check-design-mcp-diff rev1 rev2)))
    (let ((events (wire-path (wire-request "/api/review-feed" :method :get) "events")))
      (loop for (kind actor) in '(("alignment-recorded" "aligner") ("derivation-applied" "planner")
                                  ("profile-reweighted" "reviewer"))
            for event = (find kind events :test #'equal :key (lambda (e) (gethash "kind" e)))
            do (fiveam:is (and event (equal actor (gethash "actor" event))) "Actor for ~A" kind)))))

(fiveam:test synthesis-revisions-and-design-impact-over-mcp
  (with-memory-kb (kb :backend-var backend)
    (seed-source backend "source/alpha" '(("frame" :concept) ("commands" :concept) ("route-order" :invariant))
                 (invariant-facts "route-order" :dispatch-order "commands"))
    (seed-source backend "source/beta" '(("frame" :concept) ("encoder" :concept) ("encode-order" :invariant))
                 (invariant-facts "encode-order" :dispatch-order "encoder"))
    (with-test-server (:backend backend :kb kb)
      (run-synthesis-mcp-workflow))))

(defun run-suggest-merge-workflow ()
  (let ((rev1 (wire-path (synthesis-mcp-tool "create_cluster"
                           (j "{'id':'synth/editor','layer_kind':'synthesis','description':'Editor components',
                                'imports':['source/alpha','source/beta'],
                                'profile':{'name':'even','source_weights':{'source/alpha':0.5,'source/beta':0.5}}}"))
                         "cluster" "id")))
    (flet ((derive (operator sources &rest fields)
             (synthesis-mcp-tool "apply_derivation"
                                 (apply #'json-object "synth_cluster" rev1 "operator" operator
                                        "source_entities" sources "rationale" "test" fields))))
      (derive "borrow" #("source/alpha#commands") "target" (j "{'slug':'commands','canonical_name':'Commands','meta_kind':'concept'}"))
      (let ((encoder (derive "borrow" #("source/beta#encoder")
                             "target" (j "{'slug':'encoder','canonical_name':'Encoder','meta_kind':'concept'}"))))
        (fiveam:is (= 1 (length (gethash "active_invariant_conflicts" encoder)))))
      (let* ((suggested (synthesis-mcp-tool "suggest_merge" (json-object "synth_cluster" rev1) :mode "design" :agent nil))
             (component (wire-path suggested "components" 0))
             (skeleton (gethash "skeleton" component)))
        (fiveam:is (= 1 (gethash "open_conflict_count" suggested)))
        (fiveam:is (equal "merge" (gethash "suggested_operator" component)))
        (fiveam:is (equalp #("source/alpha#route-order" "source/beta#encode-order") (gethash "invariants" component)))
        (fiveam:is (equalp #("source/alpha#commands" "source/beta#encoder") (gethash "source_entities" component)))
        (fiveam:is (equal (json-string suggested)
                          (json-string (wire-request "/api/tools/suggest_merge?mode=synthesize"
                                                     :body (json-object "synth_cluster" rev1))))
                       "REST and MCP agree")
        (let ((applied (wire-request "/api/tools/apply_derivation?mode=synthesize" :body skeleton
                                     :headers '(("X-Cartulary-Agent" . "planner")))))
          (fiveam:is (equalp #() (gethash "active_invariant_conflicts" applied))
                     "the skeleton applies unchanged and clears the component")))
      (let ((cleared (synthesis-mcp-tool "suggest_merge" (json-object "synth_cluster" rev1) :agent nil)))
        (fiveam:is (zerop (gethash "open_conflict_count" cleared)))
        (fiveam:is (equalp #() (gethash "components" cleared)))))
    (synthesis-mcp-tool "create_cluster"
                        (json-object "id" "app/editor" "layer_kind" "app-design" "description" "Editor interface"
                                     "imports" (vector rev1) "allow_draft_imports" t)
                        :mode "design" :agent "designer")
    (synthesis-mcp-tool "define_type"
                        (j "{'cluster':'app/editor','type':'scenario','meta_kind':'scenario',
                             'expected_predicates':[{'slug':'realizes','cardinality':'multi','value_kind':'entity'}]}")
                        :mode "design" :agent "designer")
    (synthesis-mcp-tool "tell"
                        (j "{'cluster':'app/editor','source_ref':'design:dispatch',
                             'entities':[{'slug':'type-a-key','canonical_name':'Type a key','type':'scenario'}],
                             'facts':[{'subject':'type-a-key','predicate':'realizes',
                                       'object':{'entity':'synth/editor@rev1#merged-dispatch-order'}}]}")
                        :mode "design" :agent "designer")
    (let ((listed (synthesis-mcp-tool "list_all" (j "{'cluster':'app/editor','type':'scenario'}") :mode "design")))
      (fiveam:is (equal '(("app/editor#type-a-key" "scenario"))
                        (map 'list (lambda (entity) (list (gethash "qid" entity) (gethash "meta_kind" entity)))
                             (gethash "entities" listed)))
                 "define_type in design mode gives scenarios their meta_kind"))))

(fiveam:test suggest-merge-and-design-types-over-the-wire
  (with-memory-kb (kb :backend-var backend)
    (seed-source backend "source/alpha" '(("commands" :concept) ("route-order" :invariant))
                 (invariant-facts "route-order" :dispatch-order "commands"))
    (seed-source backend "source/beta" '(("encoder" :concept) ("encode-order" :invariant))
                 (invariant-facts "encode-order" :dispatch-order "encoder"))
    (with-test-server (:backend backend :kb kb)
      (run-suggest-merge-workflow))))

;;; Multi-replica writes against one PostgreSQL database. Each replica is its own KB with its own
;;; connection pool, as separate gateway processes would be. Run with BACKEND=postgres after
;;; scripts/services.sh up; BACKEND-RESET clears the store, so the database must be disposable.

(defparameter *replica-cluster* "replicas")
(defparameter *replica-neighbour* "replicas-neighbour")

(defun replica-kb ()
  (let ((backend (make-conformance-backend)))
    (backend-open backend)
    (engine:make-kb :backend backend)))

(defun replica-tell (kb subject &optional (cluster *replica-cluster*))
  (tell kb cluster (list (list :subject subject :predicate "note" :object (list :literal subject)))
        :agent-id "replica" :source-ref "replica-test"))

(defun in-thread (function)
  "→ a thread running FUNCTION and a function returning (values finished-p error)."
  (let ((finished nil) (failure nil))
    (values (bt:make-thread (lambda ()
                              (handler-case (progn (funcall function) (setf finished t))
                                (error (condition) (setf failure condition)))))
            (lambda () (values finished failure)))))

(defun await (predicate &key (seconds 10))
  (loop repeat (* seconds 100)
        until (funcall predicate)
        do (sleep 0.01))
  (funcall predicate))

(defun check-advisory-lock-queues-commits (a b)
  (let ((held (bt:make-semaphore)) (release (bt:make-semaphore)))
    (let ((holder (bt:make-thread
                   (lambda ()
                     (let ((postmodern:*database* (cartulary.postgres::connect-backend (engine:kb-backend a))))
                       (unwind-protect
                            (postmodern:with-transaction ()
                              (postmodern:query "SELECT pg_advisory_xact_lock(hashtext($1))" *replica-cluster* :none)
                              (bt:signal-semaphore held)
                              (bt:wait-on-semaphore release :timeout 30))
                         (postmodern:disconnect postmodern:*database*)))))))
      (bt:wait-on-semaphore held)
      (multiple-value-bind (writer writer-state) (in-thread (lambda () (replica-tell a "while-locked")))
        (multiple-value-bind (neighbour neighbour-state)
            (in-thread (lambda () (replica-tell b "unaffected" *replica-neighbour*)))
          (fiveam:is (await (lambda () (nth-value 0 (funcall neighbour-state))))
                     "the lock is per cluster: another cluster commits meanwhile")
          (bt:join-thread neighbour))
        (sleep 0.3)
        (fiveam:is (not (funcall writer-state)) "a commit waits on its cluster's advisory lock")
        (bt:signal-semaphore release)
        (bt:join-thread holder)
        (bt:join-thread writer)
        (multiple-value-bind (finished failure) (funcall writer-state)
          (fiveam:is (and finished (null failure)) "the queued commit lands once the lock is released: ~A" failure))))))

(defun run-multi-replica-postgres ()
  (let ((a (replica-kb)) (b (replica-kb)) (observer (replica-kb)))
    (unwind-protect
         (progn
           (backend-reset (engine:kb-backend a))
           (dolist (id (list *replica-cluster* *replica-neighbour*))
             (engine:create-cluster a :id id :description "replicas" :layer-kind :general :agent-id "replica-a")
             (engine:define-type a id "probe" :expected-predicates (list (list :slug "note" :cardinality :multi
                                                                               :value-kind :literal))))
           (let ((start (engine:state-version (engine:ensure-cluster-state a *replica-cluster*))))
             (engine:ensure-cluster-state b *replica-cluster*)
             (replica-tell a "a-first")
             (replica-tell b "b-first")
             (fiveam:is (<= 1 (engine:kb-retry-count b)) "a replica with a stale cache loses the CAS, reloads and retries")
             (check-advisory-lock-queues-commits a b)
             (let ((lock (bt:make-lock)) (failures '()))
               (mapc #'bt:join-thread
                     (loop for replica in (list a b)
                           for name in '("a" "b")
                           append (loop for thread below 4
                                        collect (let ((replica replica) (prefix (format nil "~A~D" name thread)))
                                                  (bt:make-thread
                                                   (lambda ()
                                                     (dotimes (i 5)
                                                       (handler-case (replica-tell replica (format nil "~A-~D" prefix i))
                                                         (error (condition)
                                                           (bt:with-lock-held (lock)
                                                             (push (princ-to-string condition) failures)))))))))))
               (fiveam:is (null failures) "every concurrent write lands: ~S" failures))
             (let ((state (engine:ensure-cluster-state observer *replica-cluster*)))
               (fiveam:is (= (+ start 43) (engine:state-version state)) "one version per commit, none lost or doubled")
               (fiveam:is (= 43 (getf (ask observer *replica-cluster* (list :predicate "note")) :total))))))
      (ignore-errors (backend-reset (engine:kb-backend observer)))
      (dolist (kb (list a b observer))
        (backend-close (engine:kb-backend kb))))))

(fiveam:test multi-replica-postgres-commits
  (if (equal "postgres" (uiop:getenv "BACKEND"))
      (run-multi-replica-postgres)
      (fiveam:skip "Set BACKEND=postgres with scripts/services.sh up to run the live multi-replica check.")))

(fiveam:test streaming-export-and-justifications-query-param
  (with-test-server ()
    (wire-request "/api/tools/create_cluster?mode=general"
                  :body (j "{'id':'stream-lab','description':'Términal ◆ streaming','layer_kind':'general'}")
                  :headers '(("X-Cartulary-Agent" . "tester")))
    (wire-request "/api/tools/tell?mode=general"
                  :body (j "{'cluster':'stream-lab','source_ref':'doc:1',
                             'entities':[{'slug':'term','canonical_name':'Términal ◆'}],
                             'facts':[{'subject':'term','predicate':'note','object':{'literal':'café ◆'}}]}")
                  :headers '(("X-Cartulary-Agent" . "tester")))
    (let* ((full (wire-request "/api/clusters/stream-lab/export?format=jsonl"
                               :method :get :type "application/x-ndjson"))
           (trimmed (wire-request "/api/clusters/stream-lab/export?format=jsonl&justifications=false"
                                  :method :get :type "application/x-ndjson"))
           (full-snap (jsonl->snapshot full))
           (trimmed-snap (jsonl->snapshot trimmed)))
      (fiveam:is (= 1 (length (snapshot-justifications full-snap))))
      (fiveam:is (null (snapshot-justifications trimmed-snap)))
      (fiveam:is (= 1 (length (snapshot-facts trimmed-snap))))
      (fiveam:is (string= "Términal ◆" (entity-canonical-name (first (snapshot-entities trimmed-snap)))))
      (fiveam:is (string= "café ◆" (object-literal-value (fact-object (first (snapshot-facts trimmed-snap))))))
      (fiveam:is (string= trimmed
                          (wire-request "/api/clusters/stream-lab/export?format=jsonl&justifications=0"
                                        :method :get :type "application/x-ndjson")))
      (fiveam:is (string= trimmed
                          (wire-request "/api/clusters/stream-lab/export?format=jsonl&justifications=no"
                                        :method :get :type "application/x-ndjson"))))
    ;; Missing cluster must return 404 JSON error before streaming headers.
    (let ((missing (wire-request "/api/clusters/does-not-exist/export?format=jsonl"
                                 :method :get :status 404)))
      (fiveam:is (equal "cluster-not-found" (wire-path missing "error" "condition"))))
    ;; Unbounded ask streams records cleanly with UTF-8 intact.
    (let ((asked (wire-request "/api/tools/ask?mode=general"
                               :body (j "{'cluster':'stream-lab','pattern':{}}"))))
      (fiveam:is (= 1 (gethash "total" asked)))
      (fiveam:is (equal "café ◆" (wire-path asked "facts" 0 "object" "literal"))))))

(defun run-inverse-ask-session (transport)
  (let ((transcript nil))
    (flet ((tool (name args &rest options)
             (let ((object (apply #'e2e-tool transport name args options)))
               (push (list name (json-string object)) transcript)
               object)))
      (tool "create_cluster" (j "{'id':'inv-lab','description':'Inverse inference E2E','layer_kind':'general'}"))
      (tool "define_type"
            (j "{'cluster':'inv-lab','type':'material','expected_predicates':[
                  {'slug':'eaten-by','cardinality':'multi','value_kind':'entity','inverse':'eats-material'}]}"))
      (tool "tell"
            (j "{'cluster':'inv-lab','source_ref':'bestiary:1','confidence':0.8,
                 'entities':[{'slug':'iron','canonical_name':'Iron','type':'material'},
                             {'slug':'rust-monster','canonical_name':'Rust Monster'}],
                 'facts':[{'subject':'iron','predicate':'eaten-by','object':{'entity':'rust-monster'}},
                          {'subject':'mithril','predicate':'eaten-by','object':{'absent':true}}]}"))
      ;; Forward -> inferred inverse over the wire.
      (let* ((asked (tool "ask" (j "{'cluster':'inv-lab','pattern':{'subject':'rust-monster','predicate':'eats-material'}}")))
             (fact (wire-path asked "facts" 0)))
        (fiveam:is (= 1 (gethash "total" asked)))
        (fiveam:is (valid-uuid-p (gethash "id" fact)))
        (fiveam:is (equal "inv-lab#rust-monster" (gethash "subject" fact)))
        (fiveam:is (equal "eats-material" (gethash "predicate" fact)))
        (fiveam:is (equal "inv-lab#iron" (wire-path fact "object" "entity")))
        (fiveam:is (equal "active" (gethash "status" fact)))
        (fiveam:is (equal "inferred:inverse" (gethash "asserted_by" fact)))
        (fiveam:is (equal "bestiary:1" (gethash "source_ref" fact)))
        (fiveam:is (= 0.8d0 (gethash "confidence" fact))))
      ;; include_inferred: false excludes synthesized inverse.
      (fiveam:is (zerop (gethash "total"
                                 (tool "ask" (j "{'cluster':'inv-lab','pattern':{'subject':'rust-monster','predicate':'eats-material'},'include_inferred':false}")))))
      ;; (:absent) fact on eaten-by does not synthesize any eats-material fact.
      (fiveam:is (= 1 (gethash "total" (tool "ask" (j "{'cluster':'inv-lab','pattern':{'predicate':'eats-material'}}")))))
      ;; Reverse direction: tell eats-material -> ask eaten-by returns synthesized inverse.
      (tool "tell"
            (j "{'cluster':'inv-lab','source_ref':'bestiary:2',
                 'facts':[{'subject':'dragon','predicate':'eats-material','object':{'entity':'gold'}}]}"))
      (let* ((rev (tool "ask" (j "{'cluster':'inv-lab','pattern':{'subject':'gold','predicate':'eaten-by'}}")))
             (fact (wire-path rev "facts" 0)))
        (fiveam:is (= 1 (gethash "total" rev)))
        (fiveam:is (equal "inv-lab#dragon" (wire-path fact "object" "entity")))
        (fiveam:is (equal "inferred:inverse" (gethash "asserted_by" fact))))
      ;; Deduplication when both directions are explicitly asserted.
      (tool "tell"
            (j "{'cluster':'inv-lab','source_ref':'bestiary:3',
                 'facts':[{'subject':'rust-monster','predicate':'eats-material','object':{'entity':'iron'}}]}"))
      (let* ((dedup (tool "ask" (j "{'cluster':'inv-lab','pattern':{'subject':'rust-monster','predicate':'eats-material'}}")))
             (fact (wire-path dedup "facts" 0)))
        (fiveam:is (= 1 (gethash "total" dedup)))
        (fiveam:is (equal "cataloguer" (gethash "asserted_by" fact)))))
    (nreverse transcript)))

(fiveam:test bidirectional-inverse-inference-over-rest-and-mcp
  (flet ((run-for (transport)
           (with-test-server (:server-var server)
             (call-with-e2e-clock-and-ids server (lambda () (run-inverse-ask-session transport))))))
    (let ((rest (run-for :rest))
          (mcp (run-for :mcp)))
      (fiveam:is (= (length rest) (length mcp)))
      (loop for r in rest for m in mcp do
        (fiveam:is (equal r m) "REST/MCP mismatch for ~A: ~S vs ~S" (first r) r m)))))

(defun run-wave-a-session (transport)
  (let ((transcript nil))
    (flet ((tool (name args &rest options)
             (let ((object (apply #'e2e-tool transport name args options)))
               (push (list name (json-string object)) transcript)
               object)))
      (tool "create_cluster" (j "{'id':'wave-a','description':'Wave A Stage 1 E2E','layer_kind':'general'}"))
      ;; Rich define_type with unique, read_only, literal_datatype, allowed_values, inverse
      (let ((dt (tool "define_type"
                      (j "{'cluster':'wave-a','type':'node','expected_version':1,
                           'expected_predicates':[
                             {'slug':'serial','cardinality':'single','value_kind':'literal',
                              'literal_datatype':'string','unique':true,'read_only':true},
                             {'slug':'status-code','cardinality':'single','value_kind':'literal',
                              'literal_datatype':'string','allowed_values':['open','closed']},
                             {'slug':'owned-by','cardinality':'single','value_kind':'entity',
                              'inverse':'owns'}]}"))))
        (fiveam:is (= 2 (gethash "cluster_version" dt))))
      ;; Stale expected_version returns 409 Conflict (stale-cluster-version)
      (let ((stale (gethash "error"
                            (tool "define_type"
                                  (j "{'cluster':'wave-a','type':'node','expected_version':1,
                                       'expected_predicates':[{'slug':'note','cardinality':'multi','value_kind':'literal'}]}")
                                  :status 409))))
        (fiveam:is (equal "stale-cluster-version" (gethash "condition" stale)))
        (fiveam:is (= -32013 (gethash "code" stale))))
      ;; Empty-facts mutate creates entities
      (let ((m0 (tool "mutate"
                      (j "{'cluster':'wave-a','expected_version':2,
                           'entities':[{'slug':'n1','canonical_name':'Node 1','type':'node'},
                                       {'slug':'n2','canonical_name':'Node 2','type':'node'},
                                       {'slug':'team-a','canonical_name':'Team A'}],
                           'facts':[]}"))))
        (fiveam:is (= 3 (gethash "cluster_version" m0)))
        (fiveam:is (= 3 (length (gethash "created_entities" m0)))))
      ;; Assert facts + test uniqueness-violation 409 Conflict
      (let* ((told (tool "tell"
                         (j "{'cluster':'wave-a','expected_version':3,'source_ref':'inv:1',
                              'facts':[{'subject':'n1','predicate':'serial','object':{'literal':'SN-1'}},
                                       {'subject':'n1','predicate':'owned-by','object':{'entity':'team-a'}}]}")))
             (sn-id (wire-path told "fact_ids" 0))
             (own-id (wire-path told "fact_ids" 1)))
        (fiveam:is (= 4 (gethash "cluster_version" told)))
        (let ((uerr (gethash "error"
                             (tool "tell"
                                   (j "{'cluster':'wave-a','source_ref':'inv:2',
                                        'facts':[{'subject':'n2','predicate':'serial','object':{'literal':'SN-1'}}]}")
                                   :status 409))))
          (fiveam:is (equal "uniqueness-violation" (gethash "condition" uerr)))
          (fiveam:is (= -32015 (gethash "code" uerr))))
        ;; Atomic mutate transfers unique read-only serial from n1 to n2
        (let ((moved (tool "mutate"
                           (json-object "cluster" "wave-a" "expected_version" 4 "source_ref" "inv:3"
                                        "untells" (vector (json-object "fact_id" sn-id "reason" "transfer"))
                                        "facts" (j "[{'subject':'n2','predicate':'serial','object':{'literal':'SN-1'}}]")
                                        "on_conflict" "reject"))))
          (fiveam:is (= 5 (gethash "cluster_version" moved)))
          (fiveam:is (equal sn-id (wire-path moved "retracted" 0))))
        ;; Explain on ephemeral inferred:inverse fact ID over REST & MCP
        (let* ((inv-asked (tool "ask" (j "{'cluster':'wave-a','pattern':{'subject':'team-a','predicate':'owns'}}")))
               (inv-fid (wire-path inv-asked "facts" 0 "id"))
               (inv-exp (tool "explain" (json-object "cluster" "wave-a" "fact_id" inv-fid))))
          (fiveam:is (equal "rule" (wire-path inv-exp "tree" "support")))
          (fiveam:is (equal "inverse-predicate" (wire-path inv-exp "tree" "rule")))
          (fiveam:is (equal "inverse-predicate" (wire-path inv-exp "tree" "mnemonic")))
          (fiveam:is (equal own-id (wire-path inv-exp "tree" "antecedents" 0 "fact_id"))))
        ;; Multi-support tell -> unjustify all -> re-tell restores fact
        (let* ((second-sup (tool "tell"
                                 (j "{'cluster':'wave-a','source_ref':'inv:4',
                                      'facts':[{'subject':'n1','predicate':'owned-by','object':{'entity':'team-a'}}]}")))
               (exp1 (tool "explain" (json-object "cluster" "wave-a" "fact_id" own-id)))
               (alt1 (wire-path exp1 "tree" "alternatives" 0 "id")))
          (fiveam:is (equal own-id (wire-path second-sup "fact_ids" 0)))
          (let ((u1 (tool "unjustify" (json-object "cluster" "wave-a" "justification_id" alt1
                                                   "reason" "drop first support"))))
            (fiveam:is (equal "active" (gethash "fact_status" u1)))
            (fiveam:is (= 1 (gethash "remaining_justifications" u1))))
          ;; Now find remaining justification via export/explain and disable it (get its id from JSONL export)
          (let* ((exp2 (tool "explain" (json-object "cluster" "wave-a" "fact_id" own-id)))
                 (snap (jsonl->snapshot (wire-request "/api/clusters/wave-a/export?format=jsonl"
                                                      :method :get :type "application/x-ndjson")))
                 (enabled-j (find-if (lambda (j)
                                       (and (string= (justification-fact-id j) own-id)
                                            (not (justification-disabled-p j))))
                                     (snapshot-justifications snap))))
            (fiveam:is (= 1 (length (wire-path exp2 "tree" "alternatives"))))
            (fiveam:is (null (wire-path exp2 "tree" "alternatives" 0 "enabled")))
            (let ((u2 (tool "unjustify" (json-object "cluster" "wave-a" "justification_id" (justification-id enabled-j)
                                                     "reason" "drop last support"))))
              (fiveam:is (equal "retracted" (gethash "fact_status" u2)))
              (fiveam:is (zerop (gethash "remaining_justifications" u2)))
              (fiveam:is (equal own-id (wire-path u2 "retracted_facts" 0))))
            ;; Re-tell restores own-id cleanly!
            (let ((restored (tool "tell"
                                  (j "{'cluster':'wave-a','source_ref':'inv:5',
                                       'facts':[{'subject':'n1','predicate':'owned-by','object':{'entity':'team-a'}}]}"))))
              (fiveam:is (equal own-id (wire-path restored "fact_ids" 0)))
              (fiveam:is (equal "active"
                                (wire-path (tool "explain" (json-object "cluster" "wave-a" "fact_id" own-id))
                                           "tree" "status"))))))))
    (nreverse transcript)))

(fiveam:test wave-a-e2e-over-rest-and-mcp
  (flet ((run-for (transport)
           (with-test-server (:server-var server)
             (call-with-e2e-clock-and-ids server (lambda () (run-wave-a-session transport))))))
    (let ((rest (run-for :rest))
          (mcp (run-for :mcp)))
      (fiveam:is (= (length rest) (length mcp)))
      (loop for r in rest for m in mcp do
        (fiveam:is (equal r m) "REST/MCP mismatch for ~A: ~S vs ~S" (first r) r m)))))

;;; Pillar A4 E2E: shared export params, Statice 466, Joshua 237.3, since_revision, and import_cluster

(defun run-pillar-a4-e2e (backend kb)
  (with-test-server (:backend backend :kb kb)
    (let ((em (string (code-char #x2014))))
      (flet ((tool (name args &key (actor "exporter") (status 200))
                  (wire-request (format nil "/api/tools/~A?mode=general" name)
                                :body args :status status
                                :headers (when actor (list (cons "X-Cartulary-Agent" actor))))))
           ;; 1. Build a rich typed cluster with em-dashes, anchors, multi-support, absent, and retracted facts
           (tool "create_cluster"
                 (json-object "id" "nh-e2e" "layer_kind" "general" "prefix" "nh"
                              "description" (format nil "Dragon ~A ontology" em)))
           (tool "define_type"
                 (j "{'cluster':'nh-e2e','type':'item','meta_kind':'concept','expected_predicates':[
                       {'slug':'ac-base','cardinality':'single','value_kind':'literal','literal_datatype':'integer'},
                       {'slug':'drop-rate','cardinality':'single','value_kind':'literal','literal_datatype':'decimal'},
                       {'slug':'magical','cardinality':'single','value_kind':'literal','literal_datatype':'boolean'},
                       {'slug':'grants-intrinsic','cardinality':'multi','value_kind':'entity','range_types':['intrinsic']}]}")
                 :actor "modeler")
           (tool "define_type"
                 (j "{'cluster':'nh-e2e','type':'intrinsic','meta_kind':'concept','expected_predicates':[
                       {'slug':'blocks-attack','cardinality':'multi','value_kind':'entity','range_types':['attack']}]}")
                 :actor "modeler")
           (tool "define_type"
                 (j "{'cluster':'nh-e2e','type':'attack','meta_kind':'concept','expected_predicates':[
                       {'slug':'element','cardinality':'single','value_kind':'literal','literal_datatype':'string'}]}")
                 :actor "modeler")
           (tool "seed_source_anchors"
                 (j "{'cluster':'nh-e2e','anchors':[
                       {'anchor_key':'src:obj','kind':'source-file','locator':'src/objects.c:1','title':'objects.c'},
                       {'anchor_key':'src:zap','kind':'source-file','locator':'src/zap.c:1','title':'zap.c'}]}")
                 :actor "seeder")
           (let* ((t1 (tool "tell"
                            (json-object
                             "cluster" "nh-e2e" "source_ref" "objects.c"
                             "source_anchor_keys" #("src:obj" "src:zap")
                             "entities" (vector
                                         (json-object "slug" "silver-scales" "type" "item"
                                                      "canonical_name" (format nil "Silver Scales ~A Mail" em))
                                         (json-object "slug" "reflection" "type" "intrinsic"
                                                      "canonical_name" "Reflection")
                                         (json-object "slug" "cold-breath" "type" "attack"
                                                      "canonical_name" "Cold Breath"))
                             "facts" (j "[
                                {'subject':'silver-scales','predicate':'ac-base','object':{'literal':9,'datatype':'integer'}},
                                {'subject':'silver-scales','predicate':'drop-rate','object':{'literal':0.25,'datatype':'decimal'}},
                                {'subject':'silver-scales','predicate':'magical','object':{'literal':true,'datatype':'boolean'}},
                                {'subject':'silver-scales','predicate':'grants-intrinsic','object':{'entity':'reflection'}},
                                {'subject':'reflection','predicate':'blocks-attack','object':{'entity':'cold-breath'}},
                                {'subject':'silver-scales','predicate':'custom-note','object':{'literal':'dragon-scale'}},
                                {'subject':'cold-breath','predicate':'element','object':{'absent':true}}]"))))
                  (rev-after-t1 (gethash "cluster_version" t1))
                  (ac-fid (wire-path t1 "fact_ids" 0))
                  ;; Second source supporting grants-intrinsic -> multi-support justification (kept under :auto!)
                  (t2 (tool "tell"
                            (j "{'cluster':'nh-e2e','source_ref':'wiki:reflection',
                                 'facts':[{'subject':'silver-scales','predicate':'grants-intrinsic','object':{'entity':'reflection'}}]}")))
                  ;; Temporary fact that gets retracted -> verifies status=active & since_revision & retracted-ids!
                  (t3 (tool "tell"
                            (j "{'cluster':'nh-e2e','source_ref':'bad-src',
                                 'entities':[{'slug':'bogus-item','type':'item','canonical_name':'Bogus'}],
                                 'facts':[{'subject':'bogus-item','predicate':'ac-base','object':{'literal':99,'datatype':'integer'}}]}")))
                  (bogus-fid (wire-path t3 "fact_ids" 0)))
             (declare (ignore t2))
             (tool "untell" (json-object "cluster" "nh-e2e" "fact_id" bogus-fid "reason" "removed bogus"))
             ;; 2. Verify JSONL export options over HTTP
             (let* ((full-jsonl (wire-request "/api/clusters/nh-e2e/export?format=jsonl"
                                              :method :get :type "application/x-ndjson"))
                    (active-jsonl (wire-request "/api/clusters/nh-e2e/export?format=jsonl&status=active&encoding=ascii-lossy&dedup_anchors=batches&justifications=auto"
                                                :method :get :type "application/x-ndjson"))
                    (escaped-jsonl (wire-request "/api/clusters/nh-e2e/export?format=jsonl&encoding=ascii-json-escape"
                                                 :method :get :type "application/x-ndjson"))
                    (sub-jsonl (wire-request "/api/clusters/nh-e2e/export?format=jsonl&status=active&subgraph=silver-scales&hops=1&closed=true"
                                             :method :get :type "application/x-ndjson"))
                    (delta-jsonl (wire-request (format nil "/api/clusters/nh-e2e/export?format=jsonl&since_revision=~D" rev-after-t1)
                                               :method :get :type "application/x-ndjson")))
               (fiveam:is-true (ascii-7bit-p active-jsonl))
               (fiveam:is (search "--" active-jsonl))
               (fiveam:is (search "\"anchor-batch\"" active-jsonl))
               (let ((active-snap (jsonl->snapshot active-jsonl)))
                 ;; Bogus retracted fact excluded; 7 active facts remain
                 (fiveam:is (= 7 (length (snapshot-facts active-snap))))
                 ;; Under justifications=auto, only the 2 multi-support justifications on grants-intrinsic remain!
                 (fiveam:is (= 2 (length (snapshot-justifications active-snap)))))
               ;; ascii-json-escape is 7-bit ASCII and decodes back to em-dash
               (fiveam:is-true (ascii-7bit-p escaped-jsonl))
               (fiveam:is (search "\\u2014" escaped-jsonl))
               (fiveam:is (search em (cluster-description (snapshot-cluster (jsonl->snapshot escaped-jsonl)))))
               ;; Subgraph 1-hop closed from silver-scales keeps silver-scales + reflection (not cold-breath, not bogus-item)
               (let ((sub-snap (jsonl->snapshot sub-jsonl)))
                 (fiveam:is (equal '("nh-e2e#reflection" "nh-e2e#silver-scales")
                                   (sort (mapcar #'entity-qid (snapshot-entities sub-snap)) #'string<))))
               ;; since_revision returns only records changed after rev-after-t1 (bogus-item, bogus-fid, multi-support)
               (let ((delta-snap (jsonl->snapshot delta-jsonl)))
                 (fiveam:is (find bogus-fid (snapshot-facts delta-snap) :key #'fact-id :test #'string=))
                 (fiveam:is (not (find ac-fid (snapshot-facts delta-snap) :key #'fact-id :test #'string=))))
               ;; 3. Verify Statice 466 (:reified-466 and :domain-466) over HTTP
               (let* ((st-reified (wire-request "/api/clusters/nh-e2e/export?format=statice&profile=reified-466&justifications=auto"
                                                :method :get :type "text/x-lisp"))
                      (st-domain (wire-request "/api/clusters/nh-e2e/export?format=statice&profile=domain-466"
                                               :method :get :type "text/x-lisp")))
                 (fiveam:is-true (ascii-7bit-p st-reified))
                 (fiveam:is-true (ascii-7bit-p st-domain))
                 (fiveam:is (search "STATICE-MODEL::THE-NULL-VALUE" st-reified))
                 (fiveam:is (search "%$ITEM-GRANTS-INTRINSIC" st-domain))
                 (fiveam:is (plusp (length (read-all-lisp-forms st-reified))))
                 (fiveam:is (plusp (length (read-all-lisp-forms st-domain)))))
               ;; 4. Verify Joshua 237.3 (:per-predicate and :typed-generic) over HTTP
               (let* ((j-pp (wire-request "/api/clusters/nh-e2e/export?format=joshua&mode=per-predicate&tms=ltms"
                                          :method :get :type "text/x-lisp"))
                      (j-tg (wire-request "/api/clusters/nh-e2e/export?format=joshua&mode=typed-generic"
                                          :method :get :type "text/x-lisp"))
                      (tg-forms (read-all-lisp-forms j-tg)))
                 (fiveam:is-true (ascii-7bit-p j-pp))
                 (fiveam:is-true (ascii-7bit-p j-tg))
                 (fiveam:is (plusp (length (read-all-lisp-forms j-pp))))
                 (fiveam:is (search "(define-predicate grants-intrinsic (item intrinsic)" j-pp))
                 (fiveam:is (search "(tell [absent-fact cold-breath element] :justification :premise)" j-pp))
                 (fiveam:is (equal (list bogus-fid) (getf (rest (first tg-forms)) :retracted-ids)))
                 (fiveam:is (find-if (lambda (f) (and (eq (first f) :a) (eq (second f) 'cold-breath))) tg-forms)))
               ;; 5. Verify POST /api/clusters/:id/import round-trip (new cluster + if_exists=error vs replace)
               (let ((imported (wire-request "/api/clusters/nh-restored/import?if_exists=error"
                                             :method :post :body full-jsonl
                                             :headers '(("X-Cartulary-Agent" . "restorer")))))
                 (fiveam:is (equal "nh-restored" (wire-path imported "cluster" "id")))
                 (fiveam:is (= 4 (wire-path imported "imported_counts" "entities")))
                 (fiveam:is (= 8 (wire-path imported "imported_counts" "facts")))
                 (fiveam:is (= 9 (wire-path imported "imported_counts" "justifications")))
                 (fiveam:is (= 3 (wire-path imported "imported_counts" "schema_cards")))
                 (fiveam:is (= 6 (wire-path imported "imported_counts" "predicate_defs")))
                 (fiveam:is (= 2 (wire-path imported "imported_counts" "anchors"))))
               ;; Second import with if_exists=error MUST fail (400)
               (wire-request "/api/clusters/nh-restored/import?if_exists=error"
                             :method :post :body full-jsonl :status 400
                             :headers '(("X-Cartulary-Agent" . "restorer")))
               ;; Export restored cluster and re-import with if_exists=replace -> lossless byte-identical equality!
               (let* ((restored-jsonl-1 (wire-request "/api/clusters/nh-restored/export?format=jsonl"
                                                      :method :get :type "application/x-ndjson"))
                      (replaced (wire-request "/api/clusters/nh-restored/import?if_exists=replace"
                                              :method :post :body restored-jsonl-1
                                              :headers '(("X-Cartulary-Agent" . "restorer"))))
                      (restored-jsonl-2 (wire-request "/api/clusters/nh-restored/export?format=jsonl"
                                                      :method :get :type "application/x-ndjson")))
                 (fiveam:is (equal "nh-restored" (wire-path replaced "cluster" "id")))
                 (fiveam:is (string= restored-jsonl-1 restored-jsonl-2)
                            "Export -> import (replace) -> export must be byte-for-byte identical")
                 ;; Verify live inference/query works on restored cluster
                 (let ((asked (tool "ask" (j "{'cluster':'nh-restored','pattern':{'subject':'silver-scales','predicate':'grants-intrinsic'}}"))))
                   (fiveam:is (= 1 (gethash "total" asked))))
                 ;; Also test MCP import_cluster tool with if_exists=replace
                 (let* ((mcp-reply (call-mcp "import_cluster"
                                             (json-object "cluster" "nh-mcp-restored"
                                                          "jsonl" full-jsonl
                                                          "if_exists" "error")
                                             :agent "mcp-restorer"))
                        (mcp-res (gethash "result" mcp-reply)))
                   (fiveam:is (eq nil (gethash "isError" mcp-res :missing)))
                   (fiveam:is (equal "nh-mcp-restored"
                                     (wire-path mcp-res "structuredContent" "cluster" "id")))))))))))

(fiveam:test pillar-a4-exporters-and-import-e2e-memory
  (with-memory-kb (kb :backend-var backend)
    (run-pillar-a4-e2e backend kb)))

(fiveam:test pillar-a4-exporters-and-import-e2e-postgres
  (if (equal (uiop:getenv "BACKEND") "postgres")
      (let* ((backend (make-conformance-backend))
             (kb (engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
        (backend-open backend)
        (unwind-protect
             (progn
               (backend-reset backend)
               (unwind-protect (run-pillar-a4-e2e backend kb)
                 (backend-reset backend)))
          (backend-close backend)))
      (fiveam:skip "BACKEND is not postgres")))

;;; Wave B E2E (memory + postgres): multi-triple query, declarative rules, Joshua defrule export, LTMS nogoods

(defun run-wave-b-e2e (backend kb)
  (with-test-server (:backend backend :kb kb)
    (flet ((tool (name args &key (actor "agent") (status 200))
                  (e2e-tool :rest name args :actor actor :status status)))
           (tool "create_cluster" (j "{'id':'nh-b','description':'NetHack Wave B E2E','layer_kind':'general'}"))
           (tool "define_type"
                 (j "{'cluster':'nh-b','type':'armor','expected_predicates':[
                       {'slug':'grants-intrinsic','cardinality':'multi','value_kind':'entity'},
                       {'slug':'cost','cardinality':'single','value_kind':'literal','literal_datatype':'integer'}]}"))
           (tool "tell"
                 (j "{'cluster':'nh-b','source_ref':'objects.c','confidence':0.85,
                      'entities':[{'slug':'red-dsm','canonical_name':'Red DSM','type':'armor'},
                                  {'slug':'fire-res','canonical_name':'Fire Resistance'},
                                  {'slug':'fire-breath','canonical_name':'Fire Breath'},
                                  {'slug':'red-dragon','canonical_name':'Red Dragon'}],
                      'facts':[{'subject':'red-dsm','predicate':'grants-intrinsic','object':{'entity':'fire-res'}},
                               {'subject':'red-dsm','predicate':'cost','object':{'literal':1200,'datatype':'integer'}},
                               {'subject':'fire-res','predicate':'blocks-attack','object':{'entity':'fire-breath'}},
                               {'subject':'red-dragon','predicate':'deals-attack','object':{'entity':'fire-breath'}}]}"))
           ;; 1. Multi-hop query over REST & MCP
           (let* ((q-args (j "{'cluster':'nh-b','clauses':[
                                {'subject':'?a','predicate':'grants-intrinsic','object':'?i'},
                                {'subject':'?i','predicate':'blocks-attack','object':'?atk'},
                                {'subject':'?m','predicate':'deals-attack','object':'?atk'},
                                {'subject':'?a','predicate':'cost','object':'?c'},
                                {'filter':{'var':'?c','op':'>=','value':1000}}],
                               'select':['?a','?m','?c'],'include_proofs':true}"))
                  (q-rest (tool "query" q-args))
                  (q-mcp (e2e-tool :mcp "query" q-args)))
             (fiveam:is (= 1 (gethash "total" q-rest)))
             (fiveam:is (equal "nh-b#red-dsm" (wire-path q-rest "bindings" 0 "?a")))
             (fiveam:is (equal "nh-b#red-dragon" (wire-path q-rest "bindings" 0 "?m")))
             (fiveam:is (= 1200 (wire-path q-rest "bindings" 0 "?c")))
             (fiveam:is (= 4 (length (wire-path q-rest "bindings" 0 "_proof" "fact_ids"))))
             (fiveam:is (string= (json-string q-rest) (json-string q-mcp))))
           ;; 2. Define :forward rule + verify :support :rule explain() + Joshua defrule export
           (let ((r-def (tool "define_rule"
                              (j "{'cluster':'nh-b','name':'counters-dragon','direction':'forward','importance':10,
                                   'body':[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'},
                                           {'subject':'?i','predicate':'blocks-attack','object':'?atk'},
                                           {'subject':'?m','predicate':'deals-attack','object':'?atk'}],
                                   'head':{'subject':'?a','predicate':'counters','object':'?m'}}"))))
             (fiveam:is (= 1 (gethash "derived_fact_count" r-def)))
             ;; Stale expected_version returns HTTP 409
             (tool "define_rule"
                   (j "{'cluster':'nh-b','name':'stale-r','direction':'backward','expected_version':0,
                        'body':{'subject':'?x','predicate':'cost','object':'?y'},
                        'head':{'subject':'?x','predicate':'price','object':'?y'}}")
                   :status 409)
             ;; Ask returns the forward-derived fact and explain() returns its :support :rule tree!
             (let* ((asked (tool "ask" (j "{'cluster':'nh-b','pattern':{'subject':'red-dsm','predicate':'counters'}}")))
                    (derived-fid (wire-path asked "facts" 0 "id"))
                    (exp (tool "explain" (json-object "cluster" "nh-b" "fact_id" derived-fid))))
               (fiveam:is (= 1 (gethash "total" asked)))
               (fiveam:is (equal "rule" (wire-path exp "tree" "support")))
               (fiveam:is (equal "counters-dragon" (wire-path exp "tree" "rule")))
               (fiveam:is (= 3 (length (wire-path exp "tree" "antecedents")))))
             ;; Export Joshua format contains real (defrule counters-dragon (:forward :importance 10) ...)
             (let ((joshua (wire-request "/api/clusters/nh-b/export?format=joshua&mode=per-predicate"
                                         :method :get :type "text/x-lisp")))
               (fiveam:is (search "(defrule counters-dragon (:forward :importance 10)" joshua)))
             ;; Trigger single-valued conflict & confirm LTMS nogoods in get_gaps and explain
             (let* ((conf (tool "tell" (j "{'cluster':'nh-b','source_ref':'alt',
                                            'facts':[{'subject':'red-dsm','predicate':'cost','object':{'literal':900,'datatype':'integer'}}]}")))
                    (conf-fid (wire-path conf "fact_ids" 0))
                    (gaps (tool "get_gaps" (j "{'cluster':'nh-b','kinds':['single-valued-contradiction']}")))
                    (exp (tool "explain" (json-object "cluster" "nh-b" "fact_id" conf-fid))))
               (fiveam:is (= 2 (length (wire-path gaps "findings" 0 "detail" "culprit_fact_ids"))))
               (fiveam:is (= 1 (length (gethash "nogoods" exp)))))))))

(fiveam:test wave-b-query-rules-and-ltms-e2e-memory
  (with-memory-kb (kb :backend-var backend)
    (run-wave-b-e2e backend kb)))

(fiveam:test wave-b-query-rules-and-ltms-e2e-postgres
  (if (equal (uiop:getenv "BACKEND") "postgres")
      (let* ((backend (make-conformance-backend))
             (kb (engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
        (backend-open backend)
        (unwind-protect
             (progn
               (backend-reset backend)
               (unwind-protect (run-wave-b-e2e backend kb)
                 (backend-reset backend)))
          (backend-close backend)))
      (fiveam:skip "BACKEND is not postgres")))

;;; Wave C E2E (memory + postgres): delete_entity, rename_entity, multi-parent & update_type preview/apply,
;;; Statice dump & Joshua derivation round-trip, /api/clusters/:id/version, and live SSE /api/events/stream!

(defun run-wave-c-e2e (backend kb)
  (with-test-server (:backend backend :kb kb)
    (flet ((tool (name args &key (actor "agent") (status 200))
                  (e2e-tool :rest name args :actor actor :status status)))
           (tool "create_cluster" (j "{'id':'wc-e2e','description':'Wave C E2E','layer_kind':'general'}"))
           ;; 1. Multiple parent_types + write-time cycle rejection + update_type preview vs apply
           (tool "define_type"
                 (j "{'cluster':'wc-e2e','type':'base-a','expected_predicates':[{'slug':'pa','cardinality':'single','value_kind':'literal'}]}"))
           (tool "define_type"
                 (j "{'cluster':'wc-e2e','type':'base-b','expected_predicates':[{'slug':'pb','cardinality':'single','value_kind':'literal'}]}"))
           (let ((child (tool "define_type"
                              (j "{'cluster':'wc-e2e','type':'child','parent_types':['base-a','base-b'],
                                   'expected_predicates':[{'slug':'pc','cardinality':'multi','value_kind':'entity'}]}"))))
             (fiveam:is (equalp #("pa" "pb" "pc") (gethash "inherited_expected" child))))
           ;; Cycle rejection returns HTTP 400
           (tool "define_type"
                 (j "{'cluster':'wc-e2e','type':'base-a','parent_type':'child',
                      'expected_predicates':[{'slug':'px','cardinality':'single','value_kind':'literal'}]}")
                 :status 400)
           (let* ((told (tool "tell"
                              (j "{'cluster':'wc-e2e','source_ref':'src1',
                                   'entities':[{'slug':'node-a','canonical_name':'Node A','type':'child'},
                                               {'slug':'node-b','canonical_name':'Node B','type':'base-a'}],
                                   'facts':[{'subject':'node-a','predicate':'pc','object':{'entity':'node-b'}},
                                            {'subject':'node-a','predicate':'pa','object':{'literal':'v1','datatype':'string'}}]}")))
                  (f-pc (wire-path told "fact_ids" 0))
                  (ver-before (gethash "cluster_version" told)))
             ;; update_type preview does not bump version
             (let ((prev (tool "update_type"
                               (j "{'cluster':'wc-e2e','type':'child',
                                    'expected_predicates':[{'slug':'pd','cardinality':'single','value_kind':'literal'}],
                                    'preview':true}"))))
               (fiveam:is (eq t (gethash "preview" prev)))
               (fiveam:is (eq nil (gethash "applied" prev)))
               (fiveam:is (= ver-before (gethash "cluster_version" prev)))
               (fiveam:is (= 1 (gethash "affected_entities" prev))))
             ;; update_type apply bumps version
             (let ((applied (tool "update_type"
                                  (j "{'cluster':'wc-e2e','type':'child',
                                       'expected_predicates':[{'slug':'pd','cardinality':'single','value_kind':'literal'}],
                                       'preview':false}"))))
               (fiveam:is (eq t (gethash "applied" applied)))
               (fiveam:is (= (1+ ver-before) (gethash "cluster_version" applied))))
             ;; 2. Fast version poll endpoint
             (let ((vinfo (wire-request "/api/clusters/wc-e2e/version" :method :get)))
               (fiveam:is (equal "wc-e2e" (gethash "cluster" vinfo)))
               (fiveam:is (= (1+ ver-before) (gethash "version" vinfo))))
             ;; 3. Live SSE stream receives a real cluster_version event from a concurrent commit!
             (let* ((sse-result nil)
                    (sse-status nil)
                    (sse-ctype nil)
                    (sse-error nil)
                    (url *wire-url*)
                    (reader (bt:make-thread
                             (lambda ()
                               (handler-case
                                   (multiple-value-bind (body status headers)
                                       (dex:request (concatenate 'string url "/api/events/stream?cluster=wc-e2e&max_events=1&timeout=5")
                                                    :method :get :keep-alive nil :proxy nil :force-string t)
                                     (setf sse-result body
                                           sse-status status
                                           sse-ctype (gethash "content-type" headers)))
                                 (error (e) (setf sse-error e))))
                             :name "wave-c-sse-reader")))
               (sleep 0.1)
               ;; Rename entity while SSE reader is subscribed!
               (let ((ren (tool "rename_entity"
                                (j "{'cluster':'wc-e2e','old_slug':'node-a','new_slug':'node-alpha'}"))))
                 (fiveam:is (equal "wc-e2e#node-alpha" (gethash "new_qid" ren)))
                 (fiveam:is (= 2 (gethash "updated_facts" ren))))
               (bt:join-thread reader)
               (fiveam:is (null sse-error) "SSE reader failed: ~A" sse-error)
               (fiveam:is (= 200 (or sse-status 0)))
               (fiveam:is (search "text/event-stream" (or sse-ctype "")))
               (fiveam:is (search "event: connected" sse-result))
               (fiveam:is (search "event: cluster_version" sse-result))
               (fiveam:is (search "\"cluster\":\"wc-e2e\"" sse-result)))
             ;; 4. Round-trip Statice dump export -> import over HTTP
             (let* ((dump (wire-request "/api/clusters/wc-e2e/export?format=statice&profile=reified-466&status=active"
                                        :method :get :type "text/x-lisp"))
                    (imp (wire-request "/api/clusters/wc-e2e-clone/import?format=statice-dump&if_exists=error"
                                       :method :post :body dump
                                       :headers '(("X-Cartulary-Agent" . "restorer")))))
               (fiveam:is (equal "wc-e2e-clone" (wire-path imp "cluster" "id")))
               (fiveam:is (= 2 (wire-path imp "imported_counts" "entities")))
               (fiveam:is (= 2 (wire-path imp "imported_counts" "facts")))
               (let ((asked (tool "ask" (j "{'cluster':'wc-e2e-clone','pattern':{'subject':'node-alpha'}}"))))
                 (fiveam:is (= 2 (gethash "total" asked)))))
             ;; 5. Joshua derivations import over HTTP + explain + untell JTMS cascade
             (let* ((sexp (format nil "(:derived :subject \"node-alpha\" :predicate \"derived-rel\" :object (:entity \"node-b\")
                                                 :rule \"e2e-joshua\" :antecedents (~S) :confidence 0.85)"
                                  f-pc))
                    (imp (wire-request "/api/clusters/wc-e2e/import?format=joshua-derivations"
                                       :method :post :body sexp
                                       :headers '(("X-Cartulary-Agent" . "joshua"))))
                    (asked (tool "ask" (j "{'cluster':'wc-e2e','pattern':{'subject':'node-alpha','predicate':'derived-rel'}}")))
                    (dfid (wire-path asked "facts" 0 "id"))
                    (exp (tool "explain" (json-object "cluster" "wc-e2e" "fact_id" dfid))))
               (fiveam:is (= 1 (wire-path imp "imported_counts" "facts")))
               (fiveam:is (equal "rule" (wire-path exp "tree" "support")))
               (fiveam:is (equal "e2e-joshua" (wire-path exp "tree" "rule")))
               ;; 6. delete_entity reject (409) vs retract (200) + hidden from list_all/ask unless include_tombstoned
               (let ((rej (tool "delete_entity"
                                (j "{'cluster':'wc-e2e','qid':'node-alpha','on_references':'reject'}")
                                :status 409)))
                 (fiveam:is (equal "entity-referenced" (wire-path rej "error" "condition"))))
               (let ((del (tool "delete_entity"
                                (j "{'cluster':'wc-e2e','qid':'node-alpha','on_references':'retract','reason':'done'}"))))
                 (fiveam:is (eq t (gethash "tombstoned" del)))
                 (fiveam:is (>= (length (gethash "retracted_facts" del)) 2)))
               (fiveam:is (= 0 (gethash "total" (tool "list_all" (j "{'cluster':'wc-e2e','type':'child'}")))))
               (fiveam:is (= 1 (gethash "total" (tool "list_all" (j "{'cluster':'wc-e2e','type':'child','include_tombstoned':true}"))))))))))

(fiveam:test wave-c-e2e-memory
  (with-memory-kb (kb :backend-var backend)
    (run-wave-c-e2e backend kb)))

(fiveam:test wave-c-e2e-postgres
  (if (equal (uiop:getenv "BACKEND") "postgres")
      (let* ((backend (make-conformance-backend))
             (kb (engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
        (backend-open backend)
        (unwind-protect
             (progn
               (backend-reset backend)
               (unwind-protect
                    (progn
                      (run-wave-c-e2e backend kb)
                      ;; Verify PostgreSQL pg_notify('cartulary_cluster', ...) fires on commit
                      (let ((listener (postmodern:connect
                                       (cartulary.postgres::db-name backend)
                                       (cartulary.postgres::db-user backend)
                                       (cartulary.postgres::db-password backend)
                                       (cartulary.postgres::db-host backend)
                                       :port (cartulary.postgres::db-port backend))))
                        (unwind-protect
                             (let ((postmodern:*database* listener))
                               (postmodern:execute "LISTEN cartulary_cluster")
                               (engine:create-cluster kb :id "pg-notify-check"
                                                         :description "pg_notify verification"
                                                         :layer-kind :general
                                                         :agent-id "tester")
                               (multiple-value-bind (channel payload)
                                   (cl-postgres:wait-for-notification listener)
                                 (fiveam:is (equal "cartulary_cluster" channel))
                                 (let ((parsed (and (stringp payload) (parse-json payload))))
                                   (fiveam:is (equal "pg-notify-check" (and parsed (gethash "cluster" parsed))))
                                   (fiveam:is (= 1 (or (and parsed (gethash "version" parsed)) 0))))))
                          (postmodern:disconnect listener))))
                 (backend-reset backend)))
          (backend-close backend)))
      (fiveam:skip "BACKEND is not postgres")))

(fiveam:test phase1b-gateway-handler-uniqueness-and-stop-server
  ;; 1. No duplicate handler clobbering between register-baseline-handlers and register-catalog-handlers
  (with-memory-kb (kb :backend-var backend :resolver nil)
    (let ((reg (gw:make-handler-registry)))
      (gw:register-baseline-handlers reg kb)
      (let ((seed-before (gw:lookup-handler "seed_source_anchors" :catalog reg))
            (scope-before (gw:lookup-handler "mark_anchor_out_of_scope" :catalog reg)))
        (fiveam:is (functionp seed-before))
        (fiveam:is (functionp scope-before))
        (gw:register-catalog-handlers reg kb)
        (fiveam:is (eq seed-before (gw:lookup-handler "seed_source_anchors" :catalog reg))
                   "register-catalog-handlers must not clobber seed_source_anchors")
        (fiveam:is (eq scope-before (gw:lookup-handler "mark_anchor_out_of_scope" :catalog reg))
                   "register-catalog-handlers must not clobber mark_anchor_out_of_scope")
        (fiveam:is (functionp (gw:lookup-handler "catalog_entity" :catalog reg))))
      ;; 2. stop-server with :soft t unregisters change listener and sets server-stopping-p
      (let ((server (gw:start-server :port 0 :backend backend :context kb)))
        (fiveam:is (not (null (gw::server-event-listener server))))
        (fiveam:is (null (gw::server-stopping-p server)))
        (gw:stop-server server :soft t)
        (fiveam:is (null (gw::server-event-listener server)))
        (fiveam:is (eq t (gw::server-stopping-p server)))))))

(fiveam:test lisp-export-and-import-e2e
  (with-memory-kb (kb :backend-var backend)
    (with-test-server (:backend backend :kb kb)
      (flet ((tool (name args &key (actor "author") (status 200))
               (wire-request (format nil "/api/tools/~A?mode=general" name)
                             :body args :status status
                             :headers (when actor (list (cons "X-Cartulary-Agent" actor))))))
        ;; Build a cluster with schema, entities (including unicode), active/retracted/absent/typed-literal facts, and rules
        (tool "create_cluster" (j "{'id':'lisp-e2e','layer_kind':'general','description':'Café — E2E cluster'}"))
        (tool "define_type"
              (j "{'cluster':'lisp-e2e','type':'node','meta_kind':'concept',
                   'expected_predicates':[{'slug':'links-to','cardinality':'multi','value_kind':'entity'},
                                          {'slug':'score','cardinality':'single','value_kind':'literal','literal_datatype':'integer'}]}"))
        (let* ((t1 (tool "tell"
                         (j "{'cluster':'lisp-e2e','source_ref':'doc#1',
                              'entities':[{'slug':'a','canonical_name':'Node A — Café','type':'node'},
                                          {'slug':'b','canonical_name':'Node B','type':'node'},
                                          {'slug':'c','canonical_name':'Node C','type':'node'}],
                              'facts':[{'subject':'a','predicate':'links-to','object':{'entity':'b'}},
                                       {'subject':'b','predicate':'links-to','object':{'entity':'c'}},
                                       {'subject':'a','predicate':'score','object':{'literal':77,'datatype':'integer'}},
                                       {'subject':'a','predicate':'obsolete','object':{'absent':true}},
                                       {'subject':'a','predicate':'temp','object':{'literal':'drop-me','datatype':'string'}}]}")))
               (f-temp (elt (gethash "fact_ids" t1) 4)))
          (tool "untell" (json-object "cluster" "lisp-e2e" "fact_id" f-temp "reason" "retracted for export test"))
          (tool "define_rule"
                (j "{'cluster':'lisp-e2e','name':'r-reach','direction':'backward','importance':2,
                     'body':{'subject':'?x','predicate':'links-to','object':'?y'},
                     'head':{'subject':'?x','predicate':'reaches','object':'?y'},
                     'enabled':true,'description':'Reachability — rule'}"))
          (tool "define_rule"
                (j "{'cluster':'lisp-e2e','name':'r-off','direction':'forward','importance':0,
                     'body':{'subject':'?x','predicate':'score','object':'?s'},
                     'head':{'subject':'?x','predicate':'scored','object':{'literal':true}},
                     'enabled':false}"))

          ;; 1. GET /api/clusters/lisp-e2e/export?format=lisp + headers + CL:EVAL + lossless POST import?format=lisp
          (multiple-value-bind (lisp-body status headers)
              (dex:request (concatenate 'string *wire-url* "/api/clusters/lisp-e2e/export?format=lisp")
                           :method :get :keep-alive nil :proxy nil :force-string t)
            (fiveam:is (= 200 status))
            (fiveam:is (equal "text/x-lisp; charset=utf-8" (gethash "content-type" headers)))
            (fiveam:is (equal "inline; filename=\"lisp-e2e.lisp\"" (gethash "content-disposition" headers)))
            (fiveam:is (search ";;;; Cartulary Lisp Snapshot" lisp-body))
            (fiveam:is (search "(in-package #:cartulary.core)" lisp-body))
            (fiveam:is (search "(make-instance 'general-cluster" lisp-body))
            (fiveam:is (search ":enabled-p nil" lisp-body))
            ;; CL:EVAL produces valid cluster-snapshot matching live snapshot
            (let* ((orig-snap (load-cluster-snapshot backend "lisp-e2e"))
                   (eval-snap (eval-lisp-snapshot-text lisp-body)))
              (fiveam:is (string= (snapshot->jsonl-string orig-snap)
                                  (snapshot->jsonl-string eval-snap))))
            ;; POST /api/clusters/lisp-e2e-clone/import?format=lisp round-trips losslessly
            (let ((imp (wire-request "/api/clusters/lisp-e2e-clone/import?format=lisp&if_exists=error"
                                     :method :post :body lisp-body
                                     :headers '(("X-Cartulary-Agent" . "restorer")))))
              (fiveam:is (equal "lisp-e2e-clone" (wire-path imp "cluster" "id")))
              (fiveam:is (= 3 (wire-path imp "imported_counts" "entities")))
              (fiveam:is (= 5 (wire-path imp "imported_counts" "facts")))
              (fiveam:is (= 1 (wire-path imp "imported_counts" "schema_cards")))
              (fiveam:is (= 2 (wire-path imp "imported_counts" "predicate_defs")))
              (fiveam:is (= 2 (wire-path imp "imported_counts" "rules")))
              ;; Verify queried facts (both asserted and inferred by imported backward rule) & rules on clone
              (let ((asked-raw (tool "ask" (j "{'cluster':'lisp-e2e-clone','pattern':{'subject':'a'},'include_inferred':false}")))
                    (asked-inf (tool "ask" (j "{'cluster':'lisp-e2e-clone','pattern':{'subject':'a'},'include_inferred':true}")))
                    (rules (tool "list_rules" (j "{'cluster':'lisp-e2e-clone'}"))))
                (fiveam:is (= 3 (gethash "total" asked-raw))) ; active links-to, score, absent
                (fiveam:is (= 4 (gethash "total" asked-inf))) ; + inferred 'reaches' via imported r-reach rule!
                (fiveam:is (= 2 (gethash "total" rules)))
                (let ((r-off (find "r-off" (coerce (gethash "rules" rules) 'list)
                                   :key (lambda (r) (gethash "name" r)) :test #'string=)))
                  (fiveam:is (not (null r-off)))
                  (fiveam:is (null (gethash "enabled" r-off))))))
            ;; MCP import_cluster with format="lisp" and if_exists="replace" works too
            (let ((mcp-imp (call-mcp "import_cluster"
                                     (json-object "cluster" "lisp-e2e-clone" "data" lisp-body
                                                  "format" "lisp" "if_exists" "replace")
                                     :agent "restorer")))
              (fiveam:is (eq nil (wire-path mcp-imp "result" "isError")))))

          ;; 2. Subgraph + hops=0 vs hops=1 + closed=true
          (let* ((sub0-body (wire-request "/api/clusters/lisp-e2e/export?format=lisp&subgraph=a&hops=0&closed=true&status=active"
                                          :method :get :type "text/x-lisp"))
                 (sub1-body (wire-request "/api/clusters/lisp-e2e/export?format=lisp&subgraph=a&hops=1&closed=true&status=active"
                                          :method :get :type "text/x-lisp"))
                 (sub0 (lisp->snapshot sub0-body))
                 (sub1 (lisp->snapshot sub1-body)))
            (fiveam:is (= 1 (length (snapshot-entities sub0))))
            (fiveam:is (= 2 (length (snapshot-facts sub0)))) ; score & absent (links-to->b excluded by closed=true)
            (fiveam:is (= 2 (length (snapshot-entities sub1)))) ; a & b
            (fiveam:is (= 3 (length (snapshot-facts sub1))))) ; a->b, score, absent (b->c excluded by closed=true)

          ;; 3. status=active & justifications=false
          (let* ((act (lisp->snapshot (wire-request "/api/clusters/lisp-e2e/export?format=lisp&status=active"
                                                    :method :get :type "text/x-lisp")))
                 (nojust (lisp->snapshot (wire-request "/api/clusters/lisp-e2e/export?format=lisp&justifications=false"
                                                       :method :get :type "text/x-lisp"))))
            (fiveam:is (= 4 (length (snapshot-facts act))))
            (fiveam:is (null (snapshot-justifications nojust))))

          ;; 4. scope=schema
          (let* ((schema-body (wire-request "/api/clusters/lisp-e2e/export?format=lisp&scope=schema"
                                            :method :get :type "text/x-lisp"))
                 (schema-snap (lisp->snapshot schema-body)))
            (fiveam:is (search "scope: schema" schema-body))
            (fiveam:is (null (snapshot-entities schema-snap)))
            (fiveam:is (null (snapshot-facts schema-snap)))
            (fiveam:is (null (snapshot-justifications schema-snap)))
            (fiveam:is (= 1 (length (snapshot-schema-cards schema-snap))))
            (fiveam:is (= 2 (length (snapshot-predicate-defs schema-snap))))
            (fiveam:is (= 2 (length (snapshot-rules schema-snap)))))

          ;; 5. encoding=ascii-lossy
          (let ((ascii-body (wire-request "/api/clusters/lisp-e2e/export?format=lisp&encoding=ascii-lossy"
                                          :method :get :type "text/x-lisp")))
            (fiveam:is (every (lambda (c) (<= (char-code c) 127)) ascii-body))
            (fiveam:is (search "Cafe -- E2E cluster" ascii-body))
            (fiveam:is (typep (lisp->snapshot ascii-body) 'cluster-snapshot))))))))
