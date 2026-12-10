(in-package #:cartulary.gateway)

(defparameter *loopback-origin*
  (ppcre:create-scanner
   "\\Ahttps?://(?:localhost|\\[::1\\]|127(?:\\.(?:0|[1-9][0-9]?|1[0-9]{2}|2[0-4][0-9]|25[0-5])){3})(?::[0-9]{1,5})?\\z"
   :case-insensitive-mode t))

(defun origin-allowed-p (server)
  ;; Match the complete serialized origin. Host and forwarding headers are client input.
  (let ((origins (loop for (key . value) in (hunchentoot:headers-in*)
                       when (eq key :origin) collect value)))
    (or (null origins)
        (and (null (cdr origins))
             (or (ppcre:scan *loopback-origin* (first origins))
                 (member (first origins) (server-cluster-origins server) :test #'string-equal))))))

(defmethod hunchentoot:acceptor-dispatch-request ((server gateway-acceptor) request)
  (setf (hunchentoot:content-type*) "application/json")
  (handler-case
      (if (origin-allowed-p server)
          (route-request (hunchentoot:script-name request))
          (http-error-body 403 "Origin forbidden"))
    (cartulary-error (e)
      (setf (hunchentoot:return-code*) (condition-rest-status e))
      (json-string (json-object "error" (wire-form e))))
    (rpc-fault (e)
      (setf (hunchentoot:return-code*) (fault-status e))
      (json-string (json-object "error" (fault-object e))))
    (error (e)
      (hunchentoot:log-message* :error "Gateway request failed: ~A" e)
      (http-error-body 500 "Internal error"))))

(defconstant +max-event-history+ 256)

(defun broadcast-event-cv (server)
  #+sbcl (sb-thread:condition-broadcast (server-event-cv server))
  #-sbcl (bt:condition-notify (server-event-cv server)))

(defun record-server-cluster-event (server cluster-id version &key commit-id agent-id action)
  "Push a lightweight cluster version-change event into SERVER's ring buffer and wake SSE listeners."
  (bt:with-lock-held ((server-event-lock server))
    (unless (server-stopping-p server)
      (let* ((seq (incf (server-event-seq server)))
             (payload (json-object "seq" seq
                                   "cluster" cluster-id
                                   "version" version
                                   "timestamp" (now-timestamp))))
        (when commit-id (setf (gethash "commit_id" payload) commit-id))
        (when agent-id (setf (gethash "agent_id" payload) agent-id))
        (when action (setf (gethash "action" payload) action))
        (let ((updated (nconc (server-event-history server) (list (cons seq payload)))))
          (when (> (length updated) +max-event-history+)
            (setf updated (nthcdr (- (length updated) +max-event-history+) updated)))
          (setf (server-event-history server) updated))
        (broadcast-event-cv server)))))

(defun start-server (&key (port 7070) (address "127.0.0.1") context backend
                       (registry *tool-handlers*) cluster-origins)
  "Start and return an acceptor. Port 0 assigns a port readable via SERVER-PORT.
CONTEXT is supplied to each registered handler. BACKEND serves export and readiness.
CLUSTER-ORIGINS lists exact trusted HTTP(S) origins in addition to loopback."
  (let ((server (make-instance 'gateway-acceptor :port port :address address
                               :context context :backend backend :registry (alexandria:copy-hash-table registry)
                               :cluster-origins (copy-list cluster-origins) :access-log-destination nil)))
    (setf (server-event-listener server)
          (register-cluster-change-listener
           (lambda (cluster-id version &key commit-id agent-id action)
             (record-server-cluster-event server cluster-id version
                                          :commit-id commit-id :agent-id agent-id :action action))))
    (handler-case (hunchentoot:start server)
      (error (e)
        (unregister-cluster-change-listener (server-event-listener server))
        (error e)))))

(defun server-port (server) (hunchentoot:acceptor-port server))

(defun stop-server (server &key soft)
  (alexandria:when-let ((listener (server-event-listener server)))
    (unregister-cluster-change-listener listener)
    (setf (server-event-listener server) nil))
  (bt:with-lock-held ((server-event-lock server))
    (setf (server-stopping-p server) t)
    (broadcast-event-cv server))
  (hunchentoot:stop server :soft soft))

(export '(start-server server-port stop-server))
