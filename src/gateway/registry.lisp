(in-package #:cartulary.gateway)

(defun make-handler-registry ()
  "Create an isolated registry. Populate it before starting its acceptor."
  (make-hash-table :test 'equal))

(defvar *tool-handlers* (make-handler-registry))

(defun register-handler (name function &optional (registry *tool-handlers*))
  "Register FUNCTION (context arguments mode agent-id) for a declared tool.
It returns a domain result plist or a JSON object. CONTEXT is passed to START-SERVER."
  (unless (find-tool name) (invalid "name" "Unknown tool ~S." name))
  (check-type function function)
  (setf (gethash name registry) function))

(defclass gateway-acceptor (hunchentoot:acceptor)
  ((registry :initarg :registry :reader server-registry)
   (context :initarg :context :reader server-context)
   (backend :initarg :backend :reader server-backend)
   (cluster-origins :initarg :cluster-origins :reader server-cluster-origins)
   (event-lock :initform (bt:make-lock "gateway-events") :reader server-event-lock)
   (event-cv :initform (bt:make-condition-variable :name "gateway-events-cv") :reader server-event-cv)
   (event-seq :initform 0 :accessor server-event-seq)
   (event-history :initform '() :accessor server-event-history)
   (event-listener :initform nil :accessor server-event-listener)
   (stopping-p :initform nil :accessor server-stopping-p)))

(defun write-tool-p (name)
  (let ((tool (find-tool name)))
    (and tool (tool-write-p tool))))

(defun lookup-handler (name mode &optional (registry *tool-handlers*))
  "Return the registered handler and its visible tool definition as two values."
  (check-vocab 'tool-mode mode :field "mode")
  (let ((tool (and (stringp name) (find-tool name mode))))
    (values (and tool (gethash name registry)) tool)))

(defun invoke-handler (handler name arguments mode server)
  (let ((agent (hunchentoot:header-in* :x-cartulary-agent)))
    (when (and (write-tool-p name)
               (or (null agent) (zerop (length (string-trim '(#\Space #\Tab) agent)))))
      (invalid "X-Cartulary-Agent" "Write tools require an agent identity."))
    (unless handler
      (error 'backend-error :backend "gateway" :cause name :message "Tool handler unavailable."))
    (let ((result (funcall handler (server-context server) arguments mode agent)))
      (if (hash-table-p result) result (result->json result)))))

(defvar *defer-record-json* nil
  "When true during HTTP/RPC tool dispatch, handlers may embed RECORD instances
directly inside JSON containers so WRITE-JSON streams them without allocating
intermediate per-record hash tables.")

(defun stream-wire-form (object)
  (typecase object
    (record object)
    (symbol (wire-form object))
    (cons (if (every (lambda (item) (typep item 'record)) object)
              object
              (mapcar #'stream-wire-form object)))
    (vector (if (stringp object) object (map 'vector #'stream-wire-form object)))
    (t (wire-form object))))

(defun baseline-result->json (plist)
  (if *defer-record-json*
      (let ((object (json-object)))
        (loop for (key value) on plist by #'cddr
              do (setf (gethash (kebab->snake key) object) (stream-wire-form value)))
        object)
      (result->json plist)))

(defun install-tool-handler (registry kb name function positional
                             &key keywords output-mode (defer-json t))
  "Install a standard tool handler that resolves KB, unpacks POSITIONAL and
KEYWORDS from the JSON arguments object, injects :AGENT-ID for write tools,
converts the result, and optionally validates the result against the tool's
output schema for OUTPUT-MODE."
  (let ((output-schema (when output-mode
                         (tool-output-schema (find-tool name output-mode)))))
    (register-handler
     name
     (lambda (context arguments mode agent-id)
       (declare (ignore mode)) ; CALL-TOOL enforces mode visibility and input schema.
       (let ((database (or kb context)))
         (unless (typep database 'cartulary.engine:knowledge-base)
           (error 'backend-error :backend "gateway" :message "No knowledge base configured."))
         (let* ((args (append (loop for field in positional collect (gethash field arguments))
                              (when (write-tool-p name) (list :agent-id agent-id))
                              ;; Preserve explicit false and let the engine default omitted keys.
                              (loop for key in keywords
                                    for field = (kebab->snake key)
                                    when (has-key-p arguments field)
                                      append (list key (gethash field arguments)))))
                (raw (apply function database args))
                (result (if (and defer-json (null output-schema))
                            (baseline-result->json raw)
                            (result->json raw))))
           (when output-schema
             (handler-case (validate-arguments output-schema result "result")
               (validation-error (e)
                 (error 'backend-error :backend "gateway" :cause name
                        :message (format nil "~A returned an invalid result: ~A" name e)))))
           result)))
     registry)))

(defun call-tool (name arguments mode &key (on-domain-error #'error))
  "Schema and visibility failures are request errors. Only invocation errors reach ON-DOMAIN-ERROR."
  (let ((server hunchentoot:*acceptor*)
        (*defer-record-json* t))
    (multiple-value-bind (handler tool) (lookup-handler name mode (server-registry server))
      (unless tool (invalid "name" "Unknown tool ~S in mode ~A." name (vocab-string mode)))
      (validate-arguments (tool-input-schema tool mode) arguments)
      (handler-case (values (invoke-handler handler name arguments mode server) nil)
        (cartulary-error (e) (funcall on-domain-error e))))))

(export '(make-handler-registry register-handler lookup-handler))
