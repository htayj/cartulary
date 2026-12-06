(in-package #:cartulary.tests)

(fiveam:def-suite resolver-conformance :in cartulary)
(fiveam:in-suite resolver-conformance)

;; The resolver contract uses only the derived vector cache. Keep resolver
;; conformance independent of which storage adapter has been implemented.
(defclass resolver-conformance-cache (storage-backend)
  ((vectors :initform (make-hash-table :test 'equal) :reader conformance-cache-vectors)))

(defmethod store-entity-vectors ((backend resolver-conformance-cache) cluster-id model rows)
  (let* ((cache (conformance-cache-vectors backend))
         (key (list cluster-id model))
         (table (or (gethash key cache)
                    (setf (gethash key cache) (make-hash-table :test 'equal)))))
    (dolist (row rows)
      (destructuring-bind (qid text-hash vector) row
        (check-type text-hash string)
        (check-type vector (simple-array single-float (384)))
        (setf (gethash qid table) (copy-seq vector))))))

(defmethod load-entity-vectors ((backend resolver-conformance-cache) cluster-id model)
  (let* ((table (gethash (list cluster-id model) (conformance-cache-vectors backend)))
         (qids (when table (sort (alexandria:hash-table-keys table) #'string>)))
         (matrix (make-array (* (length qids) 384) :element-type 'single-float)))
    (loop for qid in qids
          for offset from 0 by 384
          do (replace matrix (gethash qid table) :start1 offset))
    (values qids matrix)))

;; A loopback implementation of the wire contract gives predictable vectors
;; for ties and exercises the real HTTP provider without downloading a model.
(defclass resolver-conformance-embedder (hunchentoot:acceptor)
  ((available-p :initform t :accessor conformance-embedder-available-p)))

(defun resolver-fixture-embedding (input)
  (let ((vector (make-array 384 :initial-element 0))
        (text (string-downcase input)))
    (setf (aref vector (cond ((or (search "prism" text) (search "silver" text)) 0)
                             ((search "coupl" text) 1)
                             ((search "neutron" text) 2)
                             ((search "laser" text) 4)
                             (t 3)))
          1)
    vector))

(defmethod hunchentoot:acceptor-dispatch-request
    ((acceptor resolver-conformance-embedder) request)
  (setf (hunchentoot:content-type*) "application/json")
  (cond
    ((not (and (eq :post (hunchentoot:request-method request))
               (string= "/v1/embeddings" (hunchentoot:script-name request))))
     (setf (hunchentoot:return-code*) 404)
     "{\"error\":\"unexpected request\"}")
    ((not (conformance-embedder-available-p acceptor))
     (setf (hunchentoot:return-code*) 503)
     "{\"error\":\"fixture unavailable\"}")
    (t
     (let* ((body (parse-json (hunchentoot:raw-post-data :request request :force-text t)))
            (inputs (gethash "input" body))
            (model (gethash "model" body)))
       (unless (and (stringp model) (vectorp inputs) (not (stringp inputs))
                    (every #'stringp inputs))
         (error "Invalid embedding request: expected a model and an array of strings."))
       (json-string
        (json-object "object" "list" "model" model
                     "data" (map 'vector
                                 (let ((index -1))
                                   (lambda (text)
                                     (json-object "object" "embedding" "index" (incf index)
                                                  "embedding" (resolver-fixture-embedding text))))
                                 inputs)))))))

(defun conformance-resolver-target ()
  (let ((name (or (uiop:getenv "RESOLVER") "lexical")))
    (or (find name '("lexical" "embedding" "union") :test #'string=)
        (error "Unknown RESOLVER ~S. Use lexical, embedding, or union." name))))

(defun make-conformance-resolver (target embedder)
  (flet ((lexical ()
           (conformance-constructor :cartulary.lexical "MAKE-LEXICAL-RESOLVER"))
         (embedding ()
           (conformance-constructor
            :cartulary.embedding "MAKE-EMBEDDING-RESOLVER"
            :url (format nil "http://127.0.0.1:~D" (hunchentoot:acceptor-port embedder)))))
    (cond ((string= target "lexical") (lexical))
          ((string= target "embedding") (embedding))
          ((string= target "union") (make-union-resolver (lexical) (embedding))))))

(defun conformance-resolver-snapshot (cluster-id entities)
  (make-cluster-snapshot :cluster (conformance-cluster cluster-id) :entities entities))

(fiveam:def-fixture conformance-resolver-index ()
  (let* ((target (conformance-resolver-target))
         (embedder (unless (string= target "lexical")
                     (make-instance 'resolver-conformance-embedder
                                    :address "127.0.0.1" :port 0 :access-log-destination nil)))
         (backend (make-instance 'resolver-conformance-cache))
         (id "resolver-conformance")
         (alpha (make-entity :cluster-id id :slug "alpha-entry" :canonical-name "Prism Array"
                             :aliases '("Silver Screen") :type-slug "concept"))
         (omega (make-entity :cluster-id id :slug "omega-entry" :canonical-name "Prism Array"
                             :aliases '("Silver Screen") :type-slug "device"))
         (coupler (make-entity :cluster-id id :slug "copper-entry" :canonical-name "Axle Converter"
                               :aliases '("Channel Coupler") :type-slug "connector"))
         (entities (list omega coupler alpha)))
    (unwind-protect
         (progn
           (when embedder (hunchentoot:start embedder))
           (let ((resolver (make-conformance-resolver target embedder)))
             (index-cluster resolver backend (conformance-resolver-snapshot id entities))
             (&body)))
      (when embedder (hunchentoot:stop embedder)))))

(defun candidate-qids (candidates)
  (mapcar #'candidate-qid candidates))

(defun assert-conformance-candidate-order (candidates)
  (fiveam:is (= (length candidates) (length (remove-duplicates (candidate-qids candidates)
                                                                :test #'string=))))
  (dolist (candidate candidates)
    (fiveam:is (typep candidate 'candidate))
    (fiveam:is (<= 0 (candidate-score candidate) 1))
    (fiveam:is (vocab-member-p 'match-kind (candidate-match-kind candidate))))
  (loop for (first second) on candidates while second
        do (fiveam:is (>= (candidate-score first) (candidate-score second)))))

(fiveam:test resolver-ranking-limit-and-ties
  (fiveam:with-fixture conformance-resolver-index ()
    (fiveam:is (string= target (resolver-name resolver)))
    (multiple-value-bind (candidates degraded-p)
        (resolve-candidates resolver id "Prism Arry" :limit 3)
      (fiveam:is (not degraded-p))
      (fiveam:is (<= 2 (length candidates) 3))
      (fiveam:is (alexandria:set-equal (list (entity-qid alpha) (entity-qid omega))
                                       (subseq (candidate-qids candidates) 0 (min 2 (length candidates)))
                                       :test #'string=))
      (when (second candidates)
        (fiveam:is (= (candidate-score (first candidates)) (candidate-score (second candidates)))))
      (assert-conformance-candidate-order candidates)
      (let ((limited (resolve-candidates resolver id "Prism Arry" :limit 1)))
        (fiveam:is (= 1 (length limited)))
        (fiveam:is (equal (first (candidate-qids candidates)) (first (candidate-qids limited)))))
      (index-cluster resolver backend (conformance-resolver-snapshot id (reverse entities)))
      (fiveam:is (equal (candidate-qids candidates)
                        (candidate-qids (resolve-candidates resolver id "Prism Arry" :limit 3)))))))

(fiveam:test resolver-stored-aliases-query-aliases-and-type-filter
  (fiveam:with-fixture conformance-resolver-index ()
    (let ((expected (list (entity-qid coupler))))
      (fiveam:is (equal expected
                        (candidate-qids (resolve-candidates resolver id "Channl Coupler" :limit 1))))
      (fiveam:is (equal expected
                        (candidate-qids (resolve-candidates resolver id "unrelated words"
                                                            :aliases '("Channl Coupler") :limit 1)))))
    (multiple-value-bind (candidates degraded-p)
        (resolve-candidates resolver id "Prism Arry" :type-slug "device" :limit 1)
      (fiveam:is (not degraded-p))
      (fiveam:is (equal (list (entity-qid omega)) (candidate-qids candidates))))))

(fiveam:test resolver-incremental-add-and-drop
  (fiveam:with-fixture conformance-resolver-index ()
    (let* ((new (make-entity :cluster-id id :slug "neutron-gate" :canonical-name "Neutron Gates"))
           (query "Neutron Gats")
           (other-id "resolver-other")
           (other (make-entity :cluster-id other-id :slug "neutron-gate"
                               :canonical-name "Neutron Gates")))
      (fiveam:is (not (member (entity-qid new) (candidate-qids (resolve-candidates resolver id query))
                             :test #'string=)))
      (note-entities resolver backend id (list new))
      (fiveam:is (equal (list (entity-qid new))
                        (candidate-qids (resolve-candidates resolver id query :limit 1))))
      (fiveam:is (equal (list (entity-qid alpha))
                        (candidate-qids (resolve-candidates resolver id "Prism Arry"
                                                            :type-slug "concept" :limit 1))))
      (index-cluster resolver backend (conformance-resolver-snapshot other-id (list other)))
      (drop-cluster-index resolver id)
      (fiveam:is (null (resolve-candidates resolver id query)))
      (fiveam:is (equal (list (entity-qid other))
                        (candidate-qids (resolve-candidates resolver other-id query :limit 1))))
      (index-cluster resolver backend (conformance-resolver-snapshot id (cons new entities)))
      (fiveam:is (equal (list (entity-qid new))
                        (candidate-qids (resolve-candidates resolver id query :limit 1))))
      (let ((updated (make-entity :cluster-id id :slug "neutron-gate" :canonical-name "Laser Node")))
        (note-entities resolver backend id (list updated))
        (fiveam:is (equal (list (entity-qid updated))
                          (candidate-qids (resolve-candidates resolver id "Laser Nod" :limit 1))))))))

(fiveam:test resolver-provider-degradation
  (fiveam:with-fixture conformance-resolver-index ()
    (when embedder
      (setf (conformance-embedder-available-p embedder) nil))
    (multiple-value-bind (candidates degraded-p)
        (resolve-candidates resolver id "Prism Arrray" :type-slug "concept" :limit 1)
      (cond ((string= target "lexical")
             (fiveam:is (not degraded-p))
             (fiveam:is (equal (list (entity-qid alpha)) (candidate-qids candidates))))
            ((string= target "embedding")
             (fiveam:is-true degraded-p)
             (fiveam:is (<= (length candidates) 1)))
            ((string= target "union")
             (fiveam:is-true degraded-p)
             (fiveam:is (equal (list (entity-qid alpha)) (candidate-qids candidates)))))
      (assert-conformance-candidate-order candidates))))
