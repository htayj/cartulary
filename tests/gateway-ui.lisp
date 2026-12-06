(in-package #:cartulary.tests)

(fiveam:def-suite gateway-ui :in cartulary)
(fiveam:in-suite gateway-ui)

(defun raw-get (path &key (method :get))
  (handler-bind ((dex:http-request-failed #'dex:ignore-and-continue))
    (multiple-value-bind (text status headers)
        (dex:request (concatenate 'string *wire-url* path) :method method :keep-alive nil
                     :max-redirects 0 :proxy nil :force-string t)
      (values text status headers))))

(defmacro with-ui-server (&body body)
  `(let* ((backend (cartulary.memory:make-memory-backend))
          (kb (cartulary.engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
     (backend-open backend)
     (unwind-protect
          (let* ((server (gw:start-server :port 0 :context kb :backend backend))
                 (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
            (unwind-protect (progn ,@body) (gw:stop-server server)))
       (backend-close backend))))

(fiveam:test root-redirects-to-ui
  (with-ui-server
    (multiple-value-bind (text status headers) (raw-get "/")
      (declare (ignore text))
      (fiveam:is (= 302 status))
      (fiveam:is (search "/ui" (gethash "location" headers))))
    (wire-request "/" :method :post :status 405)))

(fiveam:test ui-page-and-headers
  (with-ui-server
    (multiple-value-bind (text status headers) (raw-get "/ui")
      (fiveam:is (= 200 status))
      (fiveam:is (equal "text/html; charset=utf-8" (gethash "content-type" headers)))
      (fiveam:is (equal "no-store" (gethash "cache-control" headers)))
      (fiveam:is (equal "nosniff" (gethash "x-content-type-options" headers)))
      (let ((csp (gethash "content-security-policy" headers)))
        (fiveam:is (search "default-src 'none'" csp))
        (fiveam:is (search "connect-src 'self'" csp))
        (fiveam:is (not (search "unsafe-inline" csp)))
        (let ((nonce (ppcre:register-groups-bind (n) ("script-src 'nonce-([0-9A-Za-z]+)'" csp) n)))
          (fiveam:is (and nonce (search (format nil "<script nonce=\"~A\">" nonce) text)))))
      (fiveam:is (search "Institutional Knowledge" text))
      (dolist (route '("list_clusters" "get_gaps" "check_catalog_gate" "get_frontier" "resolve_entity"
                       "list_all" "suggest_merge" "diff_synthesis" "/api/review-feed" "export?format="))
        (fiveam:is (search route text) "UI references ~A" route))
      (fiveam:is (not (search "innerHTML" text)))
      (fiveam:is (not (ppcre:scan "(?i)(src|href)=[\"']?https?://" text)))
      (fiveam:is (not (search "//cdn" text))))
    (multiple-value-bind (text status headers) (raw-get "/ui" :method :head)
      (fiveam:is (= 200 status))
      (fiveam:is (equal "" text))
      (fiveam:is (equal "text/html; charset=utf-8" (gethash "content-type" headers))))
    (wire-request "/ui" :method :post :status 405)))

(fiveam:test allowed-origins-env-and-lan-post
  (fiveam:is (equal '("http://192.168.7.152:7070" "https://cartulary.internal")
                    (gw::parse-allowed-origins " http://192.168.7.152:7070 , https://cartulary.internal ")))
  (fiveam:is (null (gw::parse-allowed-origins "   ")))
  (signals-validation ("CARTULARY_ALLOWED_ORIGINS")
    (gw::parse-allowed-origins "http://192.168.7.152:7070/ui"))
  (let* ((backend (cartulary.memory:make-memory-backend))
         (kb (cartulary.engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
    (backend-open backend)
    (unwind-protect
         (let* ((server (gw:start-server :port 0 :context kb :backend backend
                                         :cluster-origins '("http://192.168.7.152:7070")))
                (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
           (unwind-protect
                (progn
                  (wire-request "/api/tools/list_clusters?mode=general" :body (json-object)
                                :headers '(("Origin" . "http://192.168.7.152:7070")) :status 200)
                  (wire-request "/api/tools/list_clusters?mode=general" :body (json-object)
                                :headers '(("Origin" . "http://evil.example")) :status 403))
             (gw:stop-server server)))
      (backend-close backend))))

(fiveam:test ui-backing-routes-are-live
  (with-ui-server
    (flet ((tool (name mode args)
             (wire-request (format nil "/api/tools/~A?mode=~A" name mode) :body args
                           :headers '(("X-Cartulary-Agent" . "reviewer")))))
      (fiveam:is (equalp #() (wire-path (tool "list_clusters" "general" (json-object)) "clusters")))
      (tool "create_cluster" "general"
            (j "{'id':'lab','description':'<img src=x onerror=alert(1)>','layer_kind':'general','prefix':'hw'}"))
      (let ((clusters (wire-path (tool "list_clusters" "general" (json-object)) "clusters")))
        (fiveam:is (= 1 (length clusters)))
        (fiveam:is (equal "<img src=x onerror=alert(1)>" (wire-path clusters 0 "description")))
        (dolist (key '("id" "layer_kind" "gate_status" "version" "parent_revision" "imports"))
          (fiveam:is-true (nth-value 1 (gethash key (elt clusters 0))))))
      (fiveam:is (arrayp (wire-path (tool "get_gaps" "general" (j "{'cluster':'lab'}")) "findings")))
      (fiveam:is (arrayp (wire-path (tool "get_frontier" "general" (j "{'cluster':'lab'}")) "stubs")))
      (fiveam:is (arrayp (wire-path (wire-request "/api/review-feed?cluster=lab" :method :get) "events")))
      (fiveam:is (= 200 (nth-value 1 (raw-get "/api/clusters/lab/export?format=trig"))))
      (fiveam:is (= 200 (nth-value 1 (raw-get "/api/clusters/lab/export?format=jsonl")))))))
