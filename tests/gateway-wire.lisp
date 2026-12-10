(in-package #:cartulary.tests)

(fiveam:def-suite gateway-wire :in cartulary)
(fiveam:in-suite gateway-wire)

(defclass wire-backend (storage-backend)
  ((ready :initarg :ready :initform t :reader wire-ready-p)
   (last-include-justifications :initform :unset :accessor wire-last-include-justifications)
   (last-export-args :initform nil :accessor wire-last-export-args)))

(defmethod list-cluster-records ((backend wire-backend) &key layer)
  (declare (ignore layer))
  (unless (wire-ready-p backend) (error 'backend-error :backend "probe" :cause "offline"))
  nil)

(defmethod export-cluster ((backend wire-backend) id format stream
                           &key (include-justifications t) status encoding
                                subgraph hops closed since-revision
                                dedup-anchors justifications profile mode tms)
  (setf (wire-last-include-justifications backend) include-justifications
        (wire-last-export-args backend)
        (list :status status :encoding encoding :subgraph subgraph :hops hops
              :closed closed :since-revision since-revision :dedup-anchors dedup-anchors
              :justifications justifications :profile profile :mode mode :tms tms))
  (format stream "~A ~A~:[ NO-JUST~;~]~@[ STATUS=~A~]~@[ ENC=~A~]~@[ JUST=~A~]~@[ PROF=~A~]~@[ MODE=~A~]~@[ TMS=~A~]~%"
          id format include-justifications status encoding
          (when (eq justifications :auto) :auto) profile mode tms))

(defparameter *wire-conditions*
  '((duplicate-entity -32602 400 :field "slug" :existing-qid "a#b")
    (cluster-not-found -32004 404 :id "missing")
    (missing-source-anchor -32010 422 :cluster-id "source/a")
    (single-valued-conflict -32011 409 :predicate "owns")
    (gate-not-ready -32012 409 :cluster-id "source/b")
    (stale-cluster-version -32013 409 :expected 1 :actual 2)
    (revision-immutable -32014 409 :superseded-by "a@rev2")
    (uniqueness-violation -32015 409 :predicate "serial" :subject "a#x" :existing-subject "a#y")
    (entity-referenced -32016 409 :qid "a#x" :referencing-fact-ids '("01a24a3d-4a32-7000-8000-000000000001"))
    (backend-error -32603 503 :backend "store" :cause "offline")))

(defun wire-registry ()
  (let ((registry (gw:make-handler-registry)))
    (dolist (name (gw::all-tool-names))
      (gw:register-handler
       name (lambda (context args mode actor)
              (json-object "context" context "args" args "mode" (vocab-string mode)
                           "actor" (or actor 'null)))
       registry))
    (gw:register-handler
     "get_gaps" (lambda (context args mode actor)
                  (declare (ignore context mode actor))
                  (let ((spec (find (gethash "cluster" args) *wire-conditions* :test #'string-equal
                                    :key (lambda (entry) (symbol-name (first entry))))))
                    (if spec (apply #'error (first spec) (cdddr spec))
                        (list :findings nil :counts (json-object)))))
     registry)
    registry))

(defvar *wire-url*)

(defmacro with-wire-server ((&key (ready t)) &body body)
  `(let* ((server (gw:start-server :port 0 :context "fixture" :registry (wire-registry)
                                   :backend (make-instance 'wire-backend :ready ,ready)
                                   :cluster-origins '("https://gateway.cartulary.svc.cluster.local")))
          (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
     (unwind-protect (progn ,@body) (gw:stop-server server))))

(defun wire-request (path &key (method :post) body headers (status 200) (type "application/json"))
  (handler-bind ((dex:http-request-failed #'dex:ignore-and-continue))
    (multiple-value-bind (text actual response-headers)
        (dex:request (concatenate 'string *wire-url* path) :method method :keep-alive nil
                     :content (typecase body (null nil) (string body) (t (json-string body)))
                     :headers (acons "Content-Type" "application/json" headers)
                     :proxy nil :force-string t)
      (fiveam:is (= status actual) "~A ~A returned ~A, expected ~A: ~A" method path actual status text)
      (fiveam:is (equal type (first (uiop:split-string (gethash "content-type" response-headers)
                                                       :separator ";"))))
      (fiveam:is (null (gethash "mcp-session-id" response-headers)))
      (if (and (equal type "application/json") (plusp (length text))) (parse-json text) text))))

(defun rpc-request (method &optional (params (json-object)))
  (json-object "id" "test" "jsonrpc" "2.0" "method" method "params" params))

(defun wire-path (object &rest keys)
  (reduce (lambda (obj key) (if (integerp key) (elt obj key) (gethash key obj))) keys
          :initial-value object))

(defun call-mcp (name args &key (mode "general") agent)
  (wire-request (format nil "/mcp?mode=~A" mode)
                :body (rpc-request "tools/call" (json-object "name" name "arguments" args))
                :headers (when agent (list (cons "X-Cartulary-Agent" agent)))))

(fiveam:test mcp-lifecycle
  (with-wire-server ()
    (dolist (version '("2025-03-26" "2025-06-18" "2025-11-25" "unknown"))
      (let* ((reply (wire-request "/mcp" :body (rpc-request "initialize" (json-object "protocolVersion" version))))
             (result (gethash "result" reply)))
        (fiveam:is (equal "2.0" (gethash "jsonrpc" reply)))
        (fiveam:is (equal "test" (gethash "id" reply)))
        (fiveam:is (equal (if (equal version "unknown") "2025-11-25" version) (gethash "protocolVersion" result)))
        (fiveam:is (equal "{\"tools\":{\"listChanged\":false}}" (json-string (gethash "capabilities" result))))
        (fiveam:is (equal "cartulary" (wire-path result "serverInfo" "name")))
        (fiveam:is (equal "1.2.0" (wire-path result "serverInfo" "version")))))
    (fiveam:is (equal "" (wire-request "/mcp" :status 202
                                       :body (json-object "jsonrpc" "2.0" "method" "notifications/initialized"))))
    (fiveam:is (equal "{}" (json-string (wire-path (wire-request "/mcp" :body (rpc-request "ping")) "result"))))
    (dolist (method '(:get :delete))
      (wire-request "/mcp" :method method :status 405))
    (dolist (origin '("http://localhost:8080" "http://127.0.0.2" "http://[::1]:7070"
                      "https://gateway.cartulary.svc.cluster.local"))
      (wire-request "/mcp" :headers (list (cons "Origin" origin)) :body (rpc-request "ping")))
    (dolist (origin '("https://outside.example" "http://localhost.outside.example"
                      "http://127.0.0.1@outside.example" "null"))
      (wire-request "/mcp" :headers (list (cons "Origin" origin)) :body (rpc-request "ping") :status 403))))

(fiveam:test rpc-envelope-errors
  (with-wire-server ()
    (loop for (body code) in '(("{" -32700) ("{}" -32600) ("[]" -32600)
                               ("{\"jsonrpc\":\"1.0\",\"method\":\"ping\"}" -32600)
                               ("{\"jsonrpc\":\"2.0\",\"method\":\"ping\",\"id\":false}" -32600))
          for reply = (wire-request "/mcp" :body body :status 400)
          do (fiveam:is (= code (wire-path reply "error" "code")))
             (fiveam:is (json-null-p (gethash "id" reply))))
    (fiveam:is (= -32601 (wire-path (wire-request "/mcp" :body (rpc-request "unknown")) "error" "code")))
    (fiveam:is (= -32602 (wire-path (wire-request "/mcp?mode=invalid" :body (rpc-request "tools/list"))
                                    "error" "code")))
    (let ((batch (wire-request "/api/rpc" :body (vector (rpc-request "list_clusters")
                                                       (json-object "jsonrpc" "2.0" "method" "list_clusters")))))
      (fiveam:is (= 1 (length batch)))
      (fiveam:is (equal "test" (wire-path batch 0 "id"))))))

(fiveam:test mode-visibility-over-http
  (with-wire-server ()
    (loop for (mode . names) in *expected-mode-matrix*
          for tools = (wire-path (wire-request (format nil "/mcp?mode=~A" (vocab-string mode))
                                               :body (rpc-request "tools/list")) "result" "tools")
          do (fiveam:is (equal names (map 'list (lambda (d) (gethash "name" d)) tools)))
             (loop for d across tools
                   do (fiveam:is (equal "object" (wire-path d "inputSchema" "type")))
                      (fiveam:is (equal "object" (wire-path d "outputSchema" "type")))))
    (dolist (name '("untitled" "tell"))
      (fiveam:is (= -32602 (wire-path (call-mcp name (json-object) :mode "synthesize") "error" "code")))
      (fiveam:is (= -32602 (wire-path (wire-request (format nil "/api/tools/~A?mode=synthesize" name)
                                                    :body "{}" :status 400) "error" "code"))))))

(fiveam:test writes-and-shared-results
  (with-wire-server ()
    (let* ((args (j "{'id':'a','description':'Édition','layer_kind':'source-catalog'}"))
           (headers '(("X-Cartulary-Agent" . "writer")))
           (err (wire-path (call-mcp "create_cluster" args :mode "catalog") "result"))
           (success (wire-path (call-mcp "create_cluster" args :mode "catalog" :agent "writer") "result"))
           (object (gethash "structuredContent" success))
           (path "/api/tools/create_cluster?mode=catalog"))
      (fiveam:is (eq t (gethash "isError" err)))
      (fiveam:is (equal "X-Cartulary-Agent" (wire-path err "structuredContent" "error" "data" "field")))
      (fiveam:is (equal "validation-error" (wire-path (wire-request path :body args :status 400)
                                                     "error" "condition")))
      (fiveam:is (= -32602 (wire-path (call-mcp "create_cluster" args) "error" "code")))
      (fiveam:is (eq nil (gethash "isError" success :missing)))
      (fiveam:is (equal "writer" (gethash "actor" object)))
      (fiveam:is (equal "catalog" (gethash "mode" object)))
      (fiveam:is (equal "fixture" (gethash "context" object)))
      (fiveam:is (equalp args (gethash "args" object)))
      (fiveam:is (equal "text" (wire-path success "content" 0 "type")))
      (fiveam:is (equal (json-string object) (wire-path success "content" 0 "text")))
      (fiveam:is (equalp object (wire-request path :body args :headers headers)))
      (fiveam:is (equalp object (wire-path (wire-request "/api/rpc?mode=catalog"
                                                         :body (rpc-request "create_cluster" args)
                                                         :headers headers) "result"))))
    (fiveam:is (equal "{\"counts\":{},\"findings\":[]}"
                      (wire-path (call-mcp "get_gaps" (j "{'cluster':'a'}")) "result" "content" 0 "text")))))

(fiveam:test domain-condition-mapping-over-http
  (with-wire-server ()
    (loop for (class code status . initargs) in *wire-conditions*
          for condition = (apply #'make-condition class initargs)
          for expected = (wire-form condition)
          for args = (json-object "cluster" (condition-wire-name condition))
          for result = (wire-path (call-mcp "get_gaps" args) "result")
          for rest = (wire-request "/api/tools/get_gaps" :body args :status status)
          for rpc = (wire-request "/api/rpc" :body (rpc-request "get_gaps" args) :status status)
          do (fiveam:is (eq t (gethash "isError" result)))
             (fiveam:is (= code (wire-path result "structuredContent" "error" "code")))
             (fiveam:is (equalp expected (wire-path result "structuredContent" "error")))
             (fiveam:is (equalp expected (gethash "error" rest)))
             (fiveam:is (equalp expected (gethash "error" rpc))))))

(fiveam:test schema-invalid-arguments
  (with-wire-server ()
    (loop for (name mode json) in
          '(("ask" "general" "{'cluster':'x'}")
            ("ask" "general" "{'cluster':'x','pattern':{'extra':false}}")
            ("ask" "general" "{'cluster':'x','pattern':{'object':{'literal':1,'entity':'a'}}}")
            ("ask" "general" "{'cluster':'x','pattern':{'object':{'absent':false}}}")
            ("ask" "general" "{'cluster':'x','pattern':{'object':{'absent':true,'entity':'a'}}}")
            ("tell" "general" "{'cluster':'a','source_ref':'r','facts':[{'subject':'a','predicate':'p','object':{'absent':false}}]}")
            ("ask" "general" "{'cluster':'x','pattern':{},'include_inferred':null}")
            ("resolve_entity" "general" "{'cluster':'x','name':'n','limit':21}")
            ("resolve_entity" "general" "{'cluster':'x','name':'n','limit':1.5}")
            ("list_clusters" "general" "{'layer_kind':'GENERAL'}")
            ("tell" "catalog" "{'cluster':'a','source_ref':'a','facts':[]}")
            ("get_gaps" "general" "{'cluster':'bad id'}")
            ("mark_anchor_out_of_scope" "catalog" "{'cluster':'a','anchor_keys':['k'],'rationale':'short'}")
            ("resolve_competency_question" "catalog" "{'cluster':'a','cq_code':'q','not_supported_rationale':'r'}")
            ("reweight_synthesis_profile" "synthesize"
             "{'synth_cluster':'a','profile_name':'p','source_weights':{'bad id':1}}")
            ("reweight_synthesis_profile" "synthesize"
             "{'synth_cluster':'a','profile_name':'p','source_weights':{'b':1.01}}"))
          do (fiveam:is (= -32602 (wire-path (call-mcp name (j json) :mode mode) "error" "code"))))
    (let ((args (json-object "cluster" "a" "source_ref" "r"
                             "facts" (make-array 201 :initial-element
                                                 (j "{'subject':'a','predicate':'p','object':{'literal':false}}")))))
      (fiveam:is (= -32602 (wire-path (call-mcp "tell" args) "error" "code"))))
    (let ((reply (call-mcp "ask" (j "{'cluster':'a','pattern':{'object':{'literal':null}},'include_inferred':false}"))))
      (fiveam:is (eq nil (gethash "isError" (gethash "result" reply) :missing))))
    (let ((reply (call-mcp "ask" (j "{'cluster':'a','pattern':{'object':{'absent':true}}}"))))
      (fiveam:is (eq nil (gethash "isError" (gethash "result" reply) :missing))))
    (let ((reply (call-mcp "tell" (j "{'cluster':'a','source_ref':'r','facts':[{'subject':'a','predicate':'p','object':{'absent':true}}]}")
                           :agent "writer")))
      (fiveam:is (eq nil (gethash "isError" (gethash "result" reply) :missing))))))

(fiveam:test derivation-operator-rules
  (with-wire-server ()
    (dolist (operator (vocabulary-strings 'derivation-operator))
      (let ((args (json-object "synth_cluster" "a" "operator" operator
                               "source_entities" #("a#b" "b#c") "rationale" "r")))
        (fiveam:is (= -32602 (wire-path (call-mcp "apply_derivation" args :mode "synthesize")
                                        "error" "code")))))
    (let ((args (j "{'synth_cluster':'s','operator':'merge','source_entities':['a#x','b#y'],'rationale':'r',
                     'target':{'slug':'n','meta_kind':'concept','canonical_name':'N'},
                     'added_invariants':[{'slug':'i','statement':'s','invariant_family':'dispatch-order',
                                           'applies_to':['n']}]}")))
      (flet ((merge-call () (call-mcp "apply_derivation" args :mode "synthesize" :agent "writer")))
        (fiveam:is (= -32602 (wire-path (merge-call) "error" "code")))
        (setf (gethash "resolves" (wire-path args "added_invariants" 0)) #("a#x" "b#y"))
        (fiveam:is (eq nil (gethash "isError" (gethash "result" (merge-call)) :missing)))
        (setf (gethash "source_entities" args) #("a#x"))
        (fiveam:is (= -32602 (wire-path (merge-call) "error" "code")))))))

(fiveam:test rest-read-routes
  (with-wire-server ()
    (fiveam:is (equal "ok" (wire-path (wire-request "/healthz" :method :get) "status")))
    (fiveam:is (equal "ready" (wire-path (wire-request "/readyz" :method :get) "status")))
    (fiveam:is (equalp (j "{'since':'2026-12-01T00:00:00Z','cluster':'source/a'}")
                       (wire-path (wire-request "/api/review-feed?since=2026-12-01T00:00:00Z&cluster=source%2Fa"
                                                :method :get) "args")))
    (loop for (format type) in '(("trig" "application/trig") ("jsonl" "application/x-ndjson"))
          do (fiveam:is (equal (format nil "source/a ~A~%" (string-upcase format))
                               (wire-request (format nil "/api/clusters/source%2Fa/export?format=~A" format)
                                             :type type :method :get))))
    (dolist (param '("false" "FALSE" "0" "no" "No"))
      (fiveam:is (equal "source/a JSONL NO-JUST
"
                        (wire-request (format nil "/api/clusters/source%2Fa/export?format=jsonl&justifications=~A" param)
                                      :type "application/x-ndjson" :method :get))))
    (dolist (param '("true" "1" "yes"))
      (fiveam:is (equal "source/a JSONL
"
                        (wire-request (format nil "/api/clusters/source%2Fa/export?format=jsonl&justifications=~A" param)
                                      :type "application/x-ndjson" :method :get))))
    (fiveam:is (search "<!DOCTYPE html>"
                       (wire-request "/ui/" :method :get :type "text/html")))
    (fiveam:is (equal "" (wire-request "/ui/" :method :head :type "text/html")))
    (wire-request "/ui/" :method :post :status 405)
    (wire-request "/api/clusters/export" :method :get :status 404)
    (wire-request "/api/clusters/a/export?format=other" :method :get :status 400)
    (wire-request "/api/review-feed" :status 405)
    (wire-request "/healthz/missing" :method :get :status 404))
  (with-wire-server (:ready nil)
    (fiveam:is (equal "backend-error" (wire-path (wire-request "/readyz" :method :get :status 503)
                                                 "error" "condition")))
    (wire-request "/healthz" :method :get)))

(fiveam:test contract-1.1-tools-over-http
  (with-wire-server ()
    (let ((args (j "{'synth_cluster':'synth/mux@rev1'}")))
      (dolist (mode '("synthesize" "design"))
        (let ((result (wire-path (call-mcp "suggest_merge" args :mode mode) "result")))
          (fiveam:is (eq nil (gethash "isError" result :missing)) "suggest_merge is read-only in ~A mode" mode)
          (fiveam:is (equalp args (wire-path result "structuredContent" "args"))))
        (fiveam:is (equalp args (wire-path (wire-request (format nil "/api/tools/suggest_merge?mode=~A" mode) :body args)
                                           "args"))))
      (dolist (mode '("general" "catalog"))
        (fiveam:is (= -32602 (wire-path (call-mcp "suggest_merge" args :mode mode) "error" "code"))))
      (fiveam:is (= -32602 (wire-path (call-mcp "suggest_merge" (json-object) :mode "design") "error" "code"))))
    (let ((args (j "{'cluster':'design/mux','type':'scenario','meta_kind':'scenario',
                     'expected_predicates':[{'slug':'realizes','cardinality':'multi','value_kind':'entity'}]}")))
      (let ((anonymous (wire-path (call-mcp "define_type" args :mode "design") "result")))
        (fiveam:is (eq t (gethash "isError" anonymous)))
        (fiveam:is (equal "X-Cartulary-Agent" (wire-path anonymous "structuredContent" "error" "data" "field"))))
      (let ((defined (wire-path (call-mcp "define_type" args :mode "design" :agent "designer") "result")))
        (fiveam:is (eq nil (gethash "isError" defined :missing)))
        (fiveam:is (equal "design" (wire-path defined "structuredContent" "mode")))
        (fiveam:is (equal "designer" (wire-path defined "structuredContent" "actor"))))
      (fiveam:is (= -32602 (wire-path (call-mcp "define_type" args :mode "synthesize" :agent "designer")
                                      "error" "code"))))))

(fiveam:test pillar-a4-export-and-import-routes-over-http
  (with-wire-server ()
    ;; New export formats + text/x-lisp content-type + query parameters
    (fiveam:is (equal (format nil "source/a STATICE PROF=DOMAIN-466~%")
                      (wire-request "/api/clusters/source%2Fa/export?format=statice&profile=domain-466"
                                    :type "text/x-lisp" :method :get)))
    (fiveam:is (equal (format nil "source/a JOSHUA STATUS=ACTIVE ENC=ASCII-LOSSY MODE=TYPED-GENERIC TMS=LTMS~%")
                      (wire-request "/api/clusters/source%2Fa/export?format=joshua&status=active&encoding=ascii-lossy&mode=typed-generic&tms=ltms"
                                    :type "text/x-lisp" :method :get)))
    (fiveam:is (equal (format nil "source/a JSONL JUST=AUTO~%")
                      (wire-request "/api/clusters/source%2Fa/export?format=jsonl&justifications=auto&subgraph=a,b&hops=1&closed=true&dedup_anchors=batches&since_revision=2"
                                    :type "application/x-ndjson" :method :get)))
    ;; Invalid export query parameter values return 400
    (dolist (bad '("/api/clusters/a/export?status=bogus"
                   "/api/clusters/a/export?encoding=latin1"
                   "/api/clusters/a/export?hops=-1"
                   "/api/clusters/a/export?since_revision=abc"
                   "/api/clusters/a/export?dedup_anchors=bad"
                   "/api/clusters/a/export?justifications=maybe"
                   "/api/clusters/a/export?format=statice&profile=bad"
                   "/api/clusters/a/export?format=joshua&mode=bad"
                   "/api/clusters/a/export?format=joshua&tms=bad"))
      (wire-request bad :method :get :status 400))
    ;; POST /api/clusters/:id/import routes through import_cluster and requires X-Cartulary-Agent
    (wire-request "/api/clusters/source%2Fa/import" :method :get :status 405)
    (wire-request "/api/clusters/source%2Fa/import" :method :post :body "{\"record\":\"cluster\"}" :status 400)
    (let ((reply (wire-request "/api/clusters/source%2Fa/import?if_exists=replace"
                               :method :post
                               :body "{\"record\":\"cluster\",\"id\":\"source/a\"}"
                               :headers '(("X-Cartulary-Agent" . "restorer")))))
      (fiveam:is (equal "restorer" (gethash "actor" reply)))
      (fiveam:is (equal "source/a" (wire-path reply "args" "cluster")))
      (fiveam:is (equal "replace" (wire-path reply "args" "if_exists")))
      (fiveam:is (equal "{\"record\":\"cluster\",\"id\":\"source/a\"}" (wire-path reply "args" "jsonl"))))))

(fiveam:test wave-b-query-and-rule-tools-over-http
  (with-wire-server ()
    ;; query & list_rules are read-only in :general mode and invisible in :catalog/:synthesize/:design
    (let ((q-args (j "{'cluster':'nh','clauses':[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'}],'include_proofs':true}")))
      (let ((res (wire-path (call-mcp "query" q-args :mode "general") "result")))
        (fiveam:is (eq nil (gethash "isError" res :missing)))
        (fiveam:is (equalp q-args (wire-path res "structuredContent" "args"))))
      (dolist (mode '("catalog" "synthesize" "design"))
        (fiveam:is (= -32602 (wire-path (call-mcp "query" q-args :mode mode) "error" "code"))))
      (fiveam:is (= -32602 (wire-path (call-mcp "query" (j "{'cluster':'nh'}") :mode "general") "error" "code"))))
    ;; ask accepts clauses without pattern, and still rejects neither pattern nor clauses
    (let ((ask-clauses (j "{'cluster':'nh','clauses':[{'subject':'?x','predicate':'p','object':'?y'}],'include_imports':true,'include_proofs':true}")))
      (fiveam:is (eq nil (gethash "isError" (wire-path (call-mcp "ask" ask-clauses) "result") :missing))))
    ;; define_rule & undefine_rule require X-Cartulary-Agent; list_rules is read-only
    (let ((def-args (j "{'cluster':'nh','name':'r1','direction':'backward','importance':5,'body':{'subject':'?x','predicate':'p','object':'?y'},'head':{'subject':'?x','predicate':'q','object':'?y'}}"))
          (del-args (j "{'cluster':'nh','name':'r1'}")))
      (fiveam:is (eq t (gethash "isError" (wire-path (call-mcp "define_rule" def-args) "result"))))
      (fiveam:is (eq nil (gethash "isError" (wire-path (call-mcp "define_rule" def-args :agent "author") "result") :missing)))
      (fiveam:is (eq nil (gethash "isError" (wire-path (call-mcp "list_rules" (j "{'cluster':'nh'}")) "result") :missing)))
      (fiveam:is (eq t (gethash "isError" (wire-path (call-mcp "undefine_rule" del-args) "result"))))
      (fiveam:is (eq nil (gethash "isError" (wire-path (call-mcp "undefine_rule" del-args :agent "author") "result") :missing)))
      (fiveam:is (= -32602 (wire-path (call-mcp "define_rule" def-args :mode "catalog" :agent "author") "error" "code"))))))

(fiveam:test wave-c-tools-import-formats-and-events-routes-over-http
  (with-wire-server ()
    ;; delete_entity, rename_entity, update_type are :general write tools
    (let ((del-args (j "{'cluster':'nh','qid':'red-dsm','on_references':'retract','reason':'cleanup'}"))
          (ren-args (j "{'cluster':'nh','old_slug':'red-dsm','new_slug':'red-dragon-scale-mail'}"))
          (upd-args (j "{'cluster':'nh','type':'armor','parent_types':['equip','magic'],'preview':true}")))
      (dolist (pair (list (cons "delete_entity" del-args)
                          (cons "rename_entity" ren-args)
                          (cons "update_type" upd-args)))
        (fiveam:is (eq t (gethash "isError" (wire-path (call-mcp (car pair) (cdr pair)) "result"))))
        (fiveam:is (eq nil (gethash "isError" (wire-path (call-mcp (car pair) (cdr pair) :agent "author") "result") :missing)))
        (fiveam:is (= -32602 (wire-path (call-mcp (car pair) (cdr pair) :mode "catalog" :agent "author") "error" "code")))))
    ;; POST /api/clusters/:id/import forwards ?format=statice-dump and ?format=joshua-derivations
    (let ((st-reply (wire-request "/api/clusters/nh/import?format=statice-dump&if_exists=replace"
                                  :method :post :body "(:COMMIT-DOMAINS)"
                                  :headers '(("X-Cartulary-Agent" . "restorer"))))
          (jo-reply (wire-request "/api/clusters/nh/import?format=joshua-derivations"
                                  :method :post :body "(:derived :subject \"a\" :predicate \"p\" :object 1)"
                                  :headers '(("X-Cartulary-Agent" . "joshua")))))
      (fiveam:is (equal "statice-dump" (wire-path st-reply "args" "format")))
      (fiveam:is (equal "replace" (wire-path st-reply "args" "if_exists")))
      (fiveam:is (equal "joshua-derivations" (wire-path jo-reply "args" "format"))))
    ;; GET /api/clusters/:id/version returns 404 for unknown cluster on mock backend
    (wire-request "/api/clusters/missing/version" :method :get :status 404)
    ;; GET /api/events/stream?timeout=0 returns SSE connected event and closes cleanly
    (let ((sse (wire-request "/api/events/stream?timeout=0" :method :get :type "text/event-stream")))
      (fiveam:is (search "event: connected" sse))
      (fiveam:is (search "retry: 3000" sse)))))
