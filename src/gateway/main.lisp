(in-package #:cartulary.gateway)

(defun postgres-url-arguments (url)
  ;; The adapter accepts connection fields. Only URLs representable by those
  ;; fields are accepted, so connection options cannot be silently ignored.
  (or (handler-case
          (let* ((uri (quri:uri url))
                 (host (quri:uri-host uri))
                 (path (quri:uri-path uri))
                 (userinfo (quri:uri-userinfo uri))
                 (separator (position #\: userinfo)))
            (when (and (member (quri:uri-scheme uri) '("postgres" "postgresql") :test #'equal)
                       (plusp (length host)) (> (length path) 1)
                       (typep (or (quri:uri-port uri) 5432) '(integer 1 65535))
                       (null (quri:uri-query uri)) (null (quri:uri-fragment uri)))
              (flet ((decode (text)
                       (quri:url-decode (ppcre:regex-replace-all "[+]" text "%2B"))))
                (append (list :host host :port (or (quri:uri-port uri) 5432)
                              :database (decode (subseq path 1)))
                        (when userinfo (list :user (decode (subseq userinfo 0 separator))))
                        (when separator
                          (list :password (decode (subseq userinfo (1+ separator)))))))))
        (error () nil))
      (invalid "CARTULARY_PG_URL"
               "Expected a postgres or postgresql URL with a host and database, without query or fragment.")))

(defun backend-from-environment ()
  (let ((name (or (uiop:getenv "CARTULARY_BACKEND") "memory")))
    (cond ((string= name "memory") (cartulary.memory:make-memory-backend))
          ((string= name "postgres")
           (let ((url (uiop:getenv "CARTULARY_PG_URL")))
             (apply #'cartulary.postgres:make-postgres-backend
                    (when url (postgres-url-arguments url)))))
          ((string= name "oxigraph")
           (cartulary.oxigraph:make-oxigraph-backend
            :url (or (uiop:getenv "CARTULARY_OXIGRAPH_URL") "http://127.0.0.1:7878")))
          (t (invalid "CARTULARY_BACKEND" "Expected memory, postgres, or oxigraph.")))))

(defun available-function (package name)
  (let ((symbol (find-symbol name package)))
    (when (and symbol (fboundp symbol)) (fdefinition symbol))))

(defun resolver-from-environment ()
  (let ((name (or (uiop:getenv "CARTULARY_RESOLVER") "lexical")))
    (flet ((embedding ()
             (let ((make-embedding (available-function :cartulary.embedding "MAKE-EMBEDDING-RESOLVER")))
               (unless make-embedding
                 (invalid "CARTULARY_RESOLVER" "Embedding support is unavailable in this build."))
               (funcall make-embedding :url (or (uiop:getenv "CARTULARY_EMBEDDER_URL")
                                                "http://127.0.0.1:7979")))))
      (cond ((string= name "lexical") (cartulary.lexical:make-lexical-resolver))
            ((string= name "embedding") (embedding))
            ((string= name "union")
             (make-union-resolver (cartulary.lexical:make-lexical-resolver) (embedding)))
            (t (invalid "CARTULARY_RESOLVER" "Expected lexical, embedding, or union."))))))

(defun port-from-environment ()
  (let ((value (or (uiop:getenv "CARTULARY_PORT") "7070")))
    (let ((port (ignore-errors (parse-integer value))))
      (unless (typep port '(integer 0 65535))
        (invalid "CARTULARY_PORT" "Expected an integer from 0 to 65535."))
      port)))

(defun parse-allowed-origins (value)
  "Parse a comma-separated list of exact HTTP(S) origins (scheme://host[:port])."
  (when (and value (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) value))))
    (loop for raw in (uiop:split-string value :separator '(#\,))
          for origin = (string-trim '(#\Space #\Tab #\Newline #\Return) raw)
          when (plusp (length origin))
            collect (let ((uri (ignore-errors (quri:uri origin))))
                      (unless (and uri
                                   (member (quri:uri-scheme uri) '("http" "https") :test #'equal)
                                   (plusp (length (quri:uri-host uri)))
                                   (null (quri:uri-userinfo uri))
                                   (let ((path (quri:uri-path uri)))
                                     (or (null path) (string= path "")))
                                   (null (quri:uri-query uri))
                                   (null (quri:uri-fragment uri)))
                        (invalid "CARTULARY_ALLOWED_ORIGINS"
                                 "Expected exact HTTP(S) origin without path, query, or fragment: ~S" origin))
                      origin))))

(defun origins-from-environment ()
  (parse-allowed-origins (uiop:getenv "CARTULARY_ALLOWED_ORIGINS")))

(defun run-gateway ()
  (let* ((address (or (uiop:getenv "CARTULARY_BIND") "0.0.0.0"))
         (port (port-from-environment))
         (origins (origins-from-environment))
         (backend (backend-from-environment))
         (resolver (resolver-from-environment))
         (shutdown (sb-thread:make-semaphore))
         (server nil))
    (flet ((request-shutdown (signal info context)
             (declare (ignore signal info context))
             (sb-thread:signal-semaphore shutdown)))
      (sb-sys:enable-interrupt sb-unix:sigterm #'request-shutdown)
      (sb-sys:enable-interrupt sb-unix:sigint #'request-shutdown))
    (unwind-protect
         (progn
           (backend-open backend)
           ;; The wire server provides probes and read routes before the
           ;; inference engine and tool handlers have been implemented.
           (let ((make-kb (available-function :cartulary.engine "MAKE-KB")))
             (setf server (start-server :port port :address address :backend backend
                                        :cluster-origins origins
                                        :context (when make-kb
                                                   (funcall make-kb :backend backend :resolver resolver)))))
           (format t "Cartulary listening on ~A:~D~%" address (server-port server))
           (finish-output)
           (sb-thread:wait-on-semaphore shutdown)
           0)
      (unwind-protect
           (when server (hunchentoot:stop server :soft t))
        (backend-close backend)))))

(defun main (&optional (arguments (uiop:command-line-arguments)))
  "Run the Cartulary gateway until SIGINT or SIGTERM and return a process status."
  (sb-ext:lock-package :common-lisp)
  (sb-ext:lock-package :cl-user)
  (cond ((equal arguments '("--help"))
         (write-line "Usage: cartulary [--help]

Environment variables
  CARTULARY_BACKEND          memory (default), postgres, or oxigraph
  CARTULARY_PG_URL           PostgreSQL connection URL
  CARTULARY_OXIGRAPH_URL     Oxigraph base URL
  CARTULARY_RESOLVER         lexical (default), embedding, or union
  CARTULARY_EMBEDDER_URL     Embedding service base URL
  CARTULARY_BIND             Listening address (default 0.0.0.0)
  CARTULARY_PORT             HTTP port (default 7070, 0 assigns a free port)
  CARTULARY_ALLOWED_ORIGINS  Comma-separated exact HTTP(S) browser origins (in addition to loopback)")
         0)
        (arguments
         (format *error-output* "Usage: cartulary [--help]~%")
         2)
        (t
         (handler-case (run-gateway)
           (validation-error (condition)
             (format *error-output* "Cartulary configuration ~A: ~A~%"
                     (validation-error-field condition) (error-message condition))
             2)
           (error (condition)
             (format *error-output* "Cartulary: ~A~%" condition)
             1)))))
