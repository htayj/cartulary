(defpackage #:cartulary.oxigraph
  (:use #:cl #:cartulary.core)
  (:export #:oxigraph-backend #:make-oxigraph-backend #:snapshot->trig #:parse-n-quads))

(in-package #:cartulary.oxigraph)

(defclass oxigraph-backend (storage-backend)
  ((url :initarg :url :initarg :endpoint :reader backend-url
        :initform (or (uiop:getenv "CARTULARY_OXIGRAPH_URL") "http://127.0.0.1:7878")))
  (:documentation "HTTP client for one Cartulary Oxigraph dataset."))

;; Oxigraph 0.5.11 provides repeatable reads inside an UPDATE. Two concurrent
;; HTTP transactions can both match an old version. All writers to a cluster
;; must therefore pass through the single Stage 1 gateway. Share locks across
;; adapter instances (including aliases for the same endpoint). An active
;; writer/waiter keeps the lock alive; idle cluster locks can be collected.
(defvar *writer-locks* (make-hash-table :test 'equal :weakness :value))
(defvar *writer-locks-guard* (bt:make-lock "Oxigraph writer registry"))

(defun writer-lock (key)
  (bt:with-lock-held (*writer-locks-guard*)
    (or (gethash key *writer-locks*)
        (setf (gethash key *writer-locks*) (bt:make-lock "Oxigraph writer")))))

(defmethod commit-changeset :around ((backend oxigraph-backend) changeset)
  (bt:with-lock-held ((writer-lock (changeset-cluster-id changeset)))
    (call-next-method)))

(defmethod store-entity-vectors :around ((backend oxigraph-backend) cluster-id model rows)
  (bt:with-lock-held ((writer-lock cluster-id)) (call-next-method)))

(defmethod ensure-competency-pack :around ((backend oxigraph-backend) pack)
  (bt:with-lock-held ((writer-lock :competency-packs)) (call-next-method)))

(defun make-oxigraph-backend (&rest initargs)
  (apply #'make-instance 'oxigraph-backend initargs))

(defun http (backend path &key content content-type accept missing-ok)
  (handler-case
      (dex:request (concatenate 'string (string-right-trim "/" (backend-url backend)) path)
                   :method (if content :post :get) :content content :force-string t
                   :headers (append (when content-type (list (cons "Content-Type" content-type)))
                                    (when accept (list (cons "Accept" accept)))))
    (dex:http-request-not-found (err)
      (unless missing-ok (error 'backend-error :backend "oxigraph" :cause (princ-to-string err) :message (princ-to-string err))))
    (error (err) (error 'backend-error :backend "oxigraph" :cause (princ-to-string err) :message (princ-to-string err)))))

(defun query-store (backend query &optional (accept "application/sparql-results+json"))
  (http backend "/query" :content query :content-type "application/sparql-query" :accept accept))

(defun ask-store (backend pattern)
  (gethash "boolean" (parse-json (query-store backend (format nil "ASK { ~A }" pattern)))))

(defun update-store (backend update)
  (http backend "/update" :content update :content-type "application/sparql-update"))

(defmethod backend-open ((backend oxigraph-backend))
  (ask-store backend "")
  backend)

(defmethod backend-close ((backend oxigraph-backend))
  ;; Requests use Dexador's managed connection pool. No server/session is owned.
  backend)

(defmethod backend-reset ((backend oxigraph-backend))
  (update-store backend "DROP ALL")
  backend)
