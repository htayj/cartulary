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

(defun export-response (id)
  (check-cluster-id id)
  (let* ((backend (configured-backend))
         (format (parse-vocab 'export-format (or (hunchentoot:get-parameter "format") "jsonl")
                              :field "format"))
         (include-justifications (parse-boolean-param (hunchentoot:get-parameter "justifications") t))
         (content-type (ecase format
                         (:jsonl "application/x-ndjson")
                         (:trig "application/trig"))))
    (flet ((stream-with (writer)
             (setf (hunchentoot:content-type*) content-type)
             (let ((stream (utf-8-flexi-stream (hunchentoot:send-headers))))
               (funcall writer stream)
               (finish-output stream)
               nil)))
      (if (compute-applicable-methods #'load-cluster-snapshot (list backend id))
          (let ((snapshot (load-cluster-snapshot backend id
                                                 :include-justifications include-justifications)))
            (stream-with (lambda (stream)
                           (write-snapshot format snapshot stream
                                           :include-justifications include-justifications))))
          (stream-with (lambda (stream)
                         (export-cluster backend id format stream
                                         :include-justifications include-justifications)))))))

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
        ((equal path "/api/review-feed") (with-method :get (review-feed)))
        ((equal path "/healthz") (with-method :get (json-string (json-object "status" "ok"))))
        ((equal path "/readyz") (with-method :get (readiness)))
        (t (http-error-body 404 "Route not found"))))
