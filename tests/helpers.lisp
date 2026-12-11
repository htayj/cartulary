(defpackage #:cartulary.tests
  (:use #:cl #:cartulary.core)
  (:local-nicknames (#:gw #:cartulary.gateway))
  (:export #:cartulary
           #:statice-compat
           #:joshua-compat
           #:run-suite
           #:j
           #:json-object
           #:signals-validation
           #:with-memory-kb
           #:with-test-server
           #:*wire-url*
           #:with-wire-server
           #:wire-request
           #:rpc-request
           #:wire-path
           #:call-mcp
           #:mm-fixture
           #:mm-with-synth
           #:mm-extend
           #:mm-only
           #:mm-list
           #:mm-call
           #:mm-tool-names
           #:mm-gaps
           #:mm-count
           #:mm-gate
           #:mm-cluster-version
           #:mm-catalog-gate
           #:mm-catalog-source))

(in-package #:cartulary.tests)

(fiveam:def-suite cartulary)

(defun run-suite (name)
  "Run a registered Cartulary FiveAM suite and return true if it passes."
  (let ((suite (find-symbol (string-upcase name) :cartulary.tests)))
    (unless (and suite (fiveam:get-test suite))
      (error "Unknown Cartulary test suite ~S." name))
    (fiveam:run! suite)))

(defun j (text)
  "Parse JSON written with single quotes for readability."
  (parse-json (substitute #\" #\' text)))

(defmacro signals-validation ((&optional field) &body body)
  `(fiveam:is (eq :signalled
                  (handler-case (progn ,@body nil)
                    (validation-error (condition)
                      (declare (ignorable condition))
                      ,(if field
                           `(if (equal (validation-error-field condition) ,field) :signalled condition)
                           :signalled))))))

;;; Shared KB & HTTP server fixtures

(defvar *wire-url*)

(defmacro with-memory-kb ((kb-var &key (backend-var (gensym "BACKEND"))
                                  (resolver '(cartulary.lexical:make-lexical-resolver)))
                          &body body)
  "Open an in-memory backend, bind BACKEND-VAR and KB-VAR, and guarantee BACKEND-CLOSE on exit."
  `(let* ((,backend-var (backend-open (cartulary.memory:make-memory-backend)))
          (,kb-var (cartulary.engine:make-kb :backend ,backend-var
                                             ,@(when resolver `(:resolver ,resolver)))))
     (declare (ignorable ,backend-var ,kb-var))
     (unwind-protect (progn ,@body)
       (backend-close ,backend-var))))

(defmacro with-test-server ((&key (server-var (gensym "SERVER"))
                                  backend kb
                                  (backend-var (gensym "BACKEND"))
                                  (kb-var (gensym "KB"))
                                  (resolver '(cartulary.lexical:make-lexical-resolver))
                                  registry
                                  cluster-origins)
                            &body body)
  "Start a gateway server on an ephemeral port, bind *WIRE-URL* (and SERVER-VAR),
and guarantee GW:STOP-SERVER on exit. When BACKEND and KB are omitted, opens and closes
an ephemeral in-memory KB via WITH-MEMORY-KB (binding BACKEND-VAR and KB-VAR)."
  (let* ((start-args (append '(:port 0)
                             `(:backend ,(or backend backend-var))
                             (if registry
                                 `(:registry ,registry ,@(when kb `(:context ,kb)))
                                 `(:context ,(or kb kb-var)))
                             (when cluster-origins
                               `(:cluster-origins ,cluster-origins))))
         (server-form
           `(let* ((,server-var (gw:start-server ,@start-args))
                   (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port ,server-var))))
              (declare (ignorable ,server-var))
              (unwind-protect (progn ,@body)
                (gw:stop-server ,server-var)))))
    (if (or backend kb)
        server-form
        `(with-memory-kb (,kb-var :backend-var ,backend-var :resolver ,resolver)
           ,server-form))))

;;; JSON Schema instance validator helpers

(defparameter *schema-keywords*
  '("$schema" "$defs" "$ref" "type" "enum" "const" "pattern" "minLength" "format" "minimum" "maximum"
    "default" "properties" "required" "additionalProperties" "propertyNames" "items" "prefixItems"
    "minItems" "maxItems" "contains" "anyOf" "oneOf" "allOf" "not" "if" "then" "else" "description"))

(defparameter *json-types* '("string" "integer" "number" "boolean" "object" "array" "null"))

(defun json-array-p (value) (and (vectorp value) (not (stringp value))))

(defun json-type-p (type value)
  (cond ((string= type "string") (stringp value))
        ((string= type "integer") (integerp value))
        ((string= type "number") (realp value))
        ((string= type "boolean") (or (eq value t) (null value)))
        ((string= type "null") (eq value 'null))
        ((string= type "object") (hash-table-p value))
        ((string= type "array") (json-array-p value))))

(defun json-equal (a b) (string= (json-string a) (json-string b)))

(defun instance-errors (instance schema &optional (root schema) (path "$"))
  "Validate INSTANCE against SCHEMA for the keywords listed in *SCHEMA-KEYWORDS*."
  (let ((errors '()))
    (labels ((fail (control &rest arguments)
               (push (format nil "~A: ~?" path control arguments) errors))
             (check (value subschema suffix)
               (instance-errors value subschema root (if suffix (format nil "~A/~A" path suffix) path)))
             (valid-p (value subschema) (null (check value subschema nil)))
             (sub (value subschema suffix)
               (setf errors (append (check value subschema suffix) errors))))
      (cond
        ((eq schema t))
        ((null schema) (fail "false schema"))
        (t
         (macrolet ((with-key ((var key) &body body)
                      `(multiple-value-bind (,var present) (gethash ,key schema)
                         (when present ,@body))))
           (with-key (ref "$ref") (sub instance (gethash (subseq ref 8) (gethash "$defs" root)) nil))
           (with-key (type "type")
             (unless (some (lambda (one) (json-type-p one instance))
                           (if (json-array-p type) (coerce type 'list) (list type)))
               (fail "expected ~A, got ~S" type instance)))
           (with-key (enum "enum")
             (unless (find instance enum :test #'equal) (fail "~S not in enum" instance)))
           (with-key (const "const")
             (unless (json-equal instance const) (fail "~S is not const ~S" instance const)))
           (when (stringp instance)
             (with-key (pattern "pattern")
               (unless (ppcre:scan pattern instance) (fail "~S does not match ~A" instance pattern)))
             (with-key (min "minLength")
               (when (< (length instance) min) (fail "shorter than ~D" min))))
           (when (and (realp instance) (not (eq instance t)))
             (with-key (min "minimum") (when (< instance min) (fail "below ~A" min)))
             (with-key (max "maximum") (when (> instance max) (fail "above ~A" max))))
           (when (hash-table-p instance)
             (let ((properties (gethash "properties" schema)))
               (with-key (required "required")
                 (loop for name across required
                       unless (nth-value 1 (gethash name instance))
                         do (fail "missing required ~S" name)))
               (maphash
                (lambda (key value)
                  (multiple-value-bind (property-schema declared)
                      (if properties (gethash key properties) (values nil nil))
                    (if declared
                        (sub value property-schema key)
                        (with-key (additional "additionalProperties")
                          (if additional
                              (sub value additional key)
                              (fail "unexpected property ~S" key))))
                    (with-key (names "propertyNames") (sub key names (format nil "~A(name)" key)))))
                instance)))
           (when (json-array-p instance)
             (let ((prefix (gethash "prefixItems" schema #())))
               (loop for item across instance
                     for i from 0
                     do (if (< i (length prefix))
                            (sub item (aref prefix i) i)
                            (with-key (items "items") (sub item items i)))))
             (with-key (min "minItems") (when (< (length instance) min) (fail "fewer than ~D items" min)))
             (with-key (max "maxItems") (when (> (length instance) max) (fail "more than ~D items" max)))
             (with-key (contains "contains")
               (unless (some (lambda (item) (valid-p item contains)) instance)
                 (fail "no item matches contains"))))
           (with-key (any "anyOf")
             (unless (some (lambda (subschema) (valid-p instance subschema)) any) (fail "matches no anyOf")))
           (with-key (one "oneOf")
             (unless (= 1 (count-if (lambda (subschema) (valid-p instance subschema)) one))
               (fail "matches ~D oneOf branches" (count-if (lambda (subschema) (valid-p instance subschema)) one))))
           (with-key (all "allOf") (loop for subschema across all do (sub instance subschema nil)))
           (with-key (negated "not") (when (valid-p instance negated) (fail "matches not")))
           (with-key (condition "if")
             (if (valid-p instance condition)
                 (with-key (then "then") (sub instance then nil))
                 (with-key (else "else") (sub instance else nil))))))))
    errors))

(defun tool (name) (gw::find-tool name))

(defun input-valid-p (tool-name json-text &optional mode)
  (null (instance-errors (j json-text) (gw::tool-input-schema (tool tool-name) mode))))

(defun output-errors (tool-name value)
  (let ((schema (gw::tool-output-schema (tool tool-name))))
    (append (instance-errors value schema)
            (instance-errors (parse-json (json-string value)) schema))))

;;; Gateway wire helpers & mock wire server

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
                                dedup-anchors justifications profile mode tms scope)
  (setf (wire-last-include-justifications backend) include-justifications
        (wire-last-export-args backend)
        (list :status status :encoding encoding :subgraph subgraph :hops hops
              :closed closed :since-revision since-revision :dedup-anchors dedup-anchors
              :justifications justifications :profile profile :mode mode :tms tms :scope scope))
  (format stream "~A ~A~:[ NO-JUST~;~]~@[ STATUS=~A~]~@[ ENC=~A~]~@[ JUST=~A~]~@[ PROF=~A~]~@[ MODE=~A~]~@[ TMS=~A~]~@[ SCOPE=~A~]~%"
          id format include-justifications status encoding
          (when (eq justifications :auto) :auto) profile mode tms scope))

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

;;; Shared mini-mux fixture & HTTP helpers (used by gateway-ui and mini-mux-acceptance)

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
