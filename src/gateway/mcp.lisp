(in-package #:cartulary.gateway)

(defparameter *mcp-versions* '("2025-11-25" "2025-06-18" "2025-03-26"))

(defun initialize-result (params)
  (let ((version (gethash "protocolVersion" params)))
    (unless (stringp version) (invalid "protocolVersion" "Expected a protocol version string."))
    (json-object "protocolVersion" (or (find version *mcp-versions* :test #'string=) (first *mcp-versions*))
                 "capabilities" (json-object "tools" (json-object "listChanged" nil))
                 "serverInfo" (json-object "name" "cartulary" "version" +contract-version+))))

(defun tool-call-result (object error-p)
  (json-object "content" (vector (json-object "type" "text" "text" (json-string object)))
               "structuredContent" object "isError" error-p))

(defun mcp-method (method params mode notification)
  (unless (hash-table-p params) (invalid "params" "Expected named parameters."))
  (cond (notification
         ;; MCP notifications never have a reply or invoke a request handler.
         nil)
        ((equal method "initialize") (initialize-result params))
        ((equal method "ping") (json-object))
        ((equal method "tools/list") (tools-list-result mode))
        ((equal method "tools/call")
         (multiple-value-bind (object error-p)
             (call-tool (gethash "name" params) (gethash "arguments" params (json-object)) mode
                        :on-domain-error (lambda (e) (values (json-object "error" (wire-form e)) t)))
           (tool-call-result object error-p)))
        (t (error 'rpc-fault :code -32601 :status 200 :message "Method not found"))))
