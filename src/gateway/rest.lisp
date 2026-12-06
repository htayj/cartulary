(in-package #:cartulary.gateway)

(defun rest-rpc-method (method params mode notification)
  (declare (ignore notification))
  (call-tool method params mode))

(defun configured-backend ()
  (or (server-backend hunchentoot:*acceptor*)
      (error 'backend-error :backend "gateway" :message "No backend configured.")))

(defun readiness ()
  ;; LIST-CLUSTER-RECORDS is a read supported by every storage backend.
  (handler-case (list-cluster-records (configured-backend))
    (backend-error (e) (error e))
    (error (e) (error 'backend-error :backend "gateway" :cause e :message "Backend probe failed.")))
  (json-string (json-object "status" "ready")))

(defun export-response (id)
  (check-cluster-id id)
  (let* ((format (parse-vocab 'export-format (or (hunchentoot:get-parameter "format") "jsonl")
                              :field "format"))
         (body (with-output-to-string (stream)
                 (export-cluster (configured-backend) id format stream))))
    (setf (hunchentoot:content-type*) (ecase format (:jsonl "application/x-ndjson") (:trig "application/trig")))
    body))

(defun review-feed ()
  (let ((args (json-object)))
    (dolist (name '("since" "cluster"))
      (let ((value (hunchentoot:get-parameter name)))
        (when (and value (plusp (length value))) (setf (gethash name args) value))))
    (json-string (call-tool "get_review_feed" args :general))))

(defun http-error-body (status message)
  (setf (hunchentoot:return-code*) status)
  (json-string (json-object "error" (json-object "message" message))))

(defun redirect-to-ui ()
  (setf (hunchentoot:header-out :cache-control) "no-store")
  (hunchentoot:redirect "/ui" :code 302))

(defmacro with-method (method &body body)
  `(if (eq (hunchentoot:request-method*) ,method)
       (progn ,@body)
       (progn (setf (hunchentoot:header-out :allow) (symbol-name ,method))
              (http-error-body 405 "Method not allowed"))))

(defun route-request (path)
  (cond ((equal path "/") (with-method :get (redirect-to-ui)))
        ((equal path "/ui") (with-method :get (serve-ui)))
        ((equal path "/mcp") (with-method :post (serve-rpc #'mcp-method :mcp-p t)))
        ((equal path "/api/rpc") (with-method :post (serve-rpc #'rest-rpc-method)))
        ((alexandria:starts-with-subseq "/api/tools/" path)
         (with-method :post
           (json-string (call-tool (subseq path (length "/api/tools/")) (read-json-body) (request-mode)))))
        ((and (> (length path) (length "/api/clusters//export"))
              (alexandria:starts-with-subseq "/api/clusters/" path)
              (alexandria:ends-with-subseq "/export" path))
         (with-method :get
           (export-response (subseq path (length "/api/clusters/") (- (length path) (length "/export"))))))
        ((equal path "/api/review-feed") (with-method :get (review-feed)))
        ((equal path "/healthz") (with-method :get (json-string (json-object "status" "ok"))))
        ((equal path "/readyz") (with-method :get (readiness)))
        (t (http-error-body 404 "Route not found"))))
