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
          (push (list "export" body) transcript))))
    (nreverse transcript)))

(defun run-baseline-session (transport)
  (let* ((backend (cartulary.memory:make-memory-backend))
         (kb (cartulary.engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
    (backend-open backend)
    (unwind-protect
         (let* ((server (ecase transport
                          ;; Exercise both the normal startup path and an isolated registry bound to a KB.
                          (:rest (gw:start-server :port 0 :backend backend :context kb))
                          (:mcp (gw:start-server :port 0 :backend backend
                                                  :registry (gw:register-baseline-handlers
                                                             (gw:make-handler-registry) kb)))))
                (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
           (unwind-protect (call-with-e2e-clock-and-ids server (lambda () (baseline-session transport)))
             (gw:stop-server server)))
      (backend-close backend))))

(fiveam:test baseline-tools-over-rest-and-mcp
  (let ((rest (run-baseline-session :rest)) (mcp (run-baseline-session :mcp)))
    (fiveam:is (null (set-difference (gw::tool-names-for-mode :general) (mapcar #'first rest)
                                     :test #'equal))
               "All general tools must be exercised.")
    (fiveam:is (= (length rest) (length mcp)))
    (loop for rest-step in rest for mcp-step in mcp do
      (fiveam:is (equal rest-step mcp-step) "Transport mismatch for ~A: ~S vs ~S"
                 (first rest-step) rest-step mcp-step))))
