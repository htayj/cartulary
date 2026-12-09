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

(defun parse-boolean-param (value default)
  (if (or (null value) (zerop (length value)))
      default
      (not (member (string-downcase (string-trim '(#\Space #\Tab) value))
                   '("false" "0" "no") :test #'string=))))

(defun parse-non-negative-int-param (name value default)
  (if (or (null value) (zerop (length (string-trim '(#\Space #\Tab) value))))
      default
      (let ((trimmed (string-trim '(#\Space #\Tab) value)))
        (handler-case
            (let ((n (parse-integer trimmed :junk-allowed nil)))
              (unless (>= n 0)
                (invalid name "~S must be a non-negative integer." value))
              n)
          (parse-error ()
            (invalid name "~S is not a valid non-negative integer." value))))))

(defun parse-optional-vocab-param (vocabulary name value)
  (let ((trimmed (and value (string-trim '(#\Space #\Tab) value))))
    (when (and trimmed (plusp (length trimmed)))
      (parse-vocab vocabulary trimmed :field name))))

(defun parse-justifications-param (value)
  "Parse justifications query param: NIL/empty -> :true, false/0/no -> :false, true/1/yes -> :true, auto -> :auto."
  (let ((trimmed (and value (string-downcase (string-trim '(#\Space #\Tab) value)))))
    (cond ((or (null trimmed) (zerop (length trimmed))) :true)
          ((member trimmed '("true" "1" "yes") :test #'string=) :true)
          ((member trimmed '("false" "0" "no") :test #'string=) :false)
          ((string= trimmed "auto") :auto)
          (t (invalid "justifications" "~S is not one of true, false, auto." value)))))

(defun export-response (id)
  (check-cluster-id id)
  (let* ((backend (configured-backend))
         (format (parse-vocab 'export-format (or (hunchentoot:get-parameter "format") "jsonl")
                              :field "format"))
         (status (parse-optional-vocab-param 'export-status "status"
                                             (hunchentoot:get-parameter "status")))
         (encoding (parse-optional-vocab-param 'export-encoding "encoding"
                                               (hunchentoot:get-parameter "encoding")))
         (subgraph-raw (hunchentoot:get-parameter "subgraph"))
         (subgraph (when (and subgraph-raw (plusp (length (string-trim '(#\Space #\Tab) subgraph-raw))))
                     subgraph-raw))
         (hops (parse-non-negative-int-param "hops" (hunchentoot:get-parameter "hops") 0))
         (closed (parse-boolean-param (hunchentoot:get-parameter "closed") t))
         (since-revision (parse-non-negative-int-param "since_revision"
                                                       (hunchentoot:get-parameter "since_revision") nil))
         (dedup-anchors (parse-optional-vocab-param 'export-anchor-mode "dedup_anchors"
                                                    (hunchentoot:get-parameter "dedup_anchors")))
         (justifications (parse-justifications-param (hunchentoot:get-parameter "justifications")))
         (include-justifications (not (eq justifications :false)))
         (profile (parse-optional-vocab-param 'statice-profile "profile"
                                              (hunchentoot:get-parameter "profile")))
         (mode (parse-optional-vocab-param 'joshua-mode "mode"
                                           (hunchentoot:get-parameter "mode")))
         (tms (parse-optional-vocab-param 'joshua-tms "tms"
                                          (hunchentoot:get-parameter "tms")))
         (content-type (ecase format
                         (:jsonl "application/x-ndjson")
                         (:trig "application/trig")
                         (:statice "text/x-lisp")
                         (:joshua "text/x-lisp")))
         (export-args (list :include-justifications include-justifications
                            :status status
                            :encoding encoding
                            :subgraph subgraph
                            :hops hops
                            :closed closed
                            :since-revision since-revision
                            :dedup-anchors dedup-anchors
                            :justifications justifications
                            :profile profile
                            :mode mode
                            :tms tms)))
    (flet ((stream-with (writer)
             (setf (hunchentoot:content-type*) content-type)
             (let ((stream (utf-8-flexi-stream (hunchentoot:send-headers))))
               (funcall writer stream)
               (finish-output stream)
               nil)))
      (if (compute-applicable-methods #'load-cluster-snapshot (list backend id))
          (let* ((snapshot (load-cluster-snapshot backend id
                                                  :include-justifications include-justifications))
                 (events (when since-revision
                           (list-events backend :cluster-id id))))
            (stream-with (lambda (stream)
                           (let ((*export-events* events))
                             (apply #'write-snapshot format snapshot stream export-args)))))
          (stream-with (lambda (stream)
                         (apply #'export-cluster backend id format stream export-args)))))))

(defun import-response (id)
  (check-cluster-id id)
  (let* ((raw (hunchentoot:raw-post-data :force-binary t))
         (body (if raw (flexi-streams:octets-to-string raw :external-format :utf-8) ""))
         (if-exists-raw (hunchentoot:get-parameter "if_exists"))
         (if-exists (if (and if-exists-raw (plusp (length (string-trim '(#\Space #\Tab) if-exists-raw))))
                        (string-trim '(#\Space #\Tab) if-exists-raw)
                        "error"))
         (args (json-object "cluster" id "jsonl" body "if_exists" if-exists)))
    (stream-json-response (call-tool "import_cluster" args :general))))

(defun review-feed ()
  (let ((args (json-object)))
    (dolist (name '("since" "cluster"))
      (let ((value (hunchentoot:get-parameter name)))
        (when (and value (plusp (length value))) (setf (gethash name args) value))))
    (stream-json-response (call-tool "get_review_feed" args :general))))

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
  (cond ((equal path "/")
         (if (member (hunchentoot:request-method*) '(:get :head))
             (redirect-to-ui)
             (progn (setf (hunchentoot:header-out :allow) "GET, HEAD")
                    (http-error-body 405 "Method not allowed"))))
        ((member path '("/ui" "/ui/") :test #'string=)
         (case (hunchentoot:request-method*)
           (:get (serve-ui))
           (:head (serve-ui) "")
           (otherwise (setf (hunchentoot:header-out :allow) "GET, HEAD")
                      (http-error-body 405 "Method not allowed"))))
        ((equal path "/mcp") (with-method :post (serve-rpc #'mcp-method :mcp-p t)))
        ((equal path "/api/rpc") (with-method :post (serve-rpc #'rest-rpc-method)))
        ((alexandria:starts-with-subseq "/api/tools/" path)
         (with-method :post
           (stream-json-response
            (call-tool (subseq path (length "/api/tools/")) (read-json-body) (request-mode)))))
        ((and (> (length path) (length "/api/clusters//export"))
              (alexandria:starts-with-subseq "/api/clusters/" path)
              (alexandria:ends-with-subseq "/export" path))
         (with-method :get
           (export-response (subseq path (length "/api/clusters/") (- (length path) (length "/export"))))))
        ((and (> (length path) (length "/api/clusters//import"))
              (alexandria:starts-with-subseq "/api/clusters/" path)
              (alexandria:ends-with-subseq "/import" path))
         (with-method :post
           (import-response (subseq path (length "/api/clusters/") (- (length path) (length "/import"))))))
        ((equal path "/api/review-feed") (with-method :get (review-feed)))
        ((equal path "/healthz") (with-method :get (json-string (json-object "status" "ok"))))
        ((equal path "/readyz") (with-method :get (readiness)))
        (t (http-error-body 404 "Route not found"))))
