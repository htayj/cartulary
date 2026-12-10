(in-package #:cartulary.tests)

(fiveam:def-suite backend-conformance :in cartulary)
(fiveam:in-suite backend-conformance)

(defun conformance-constructor (package name &rest arguments)
  ;; Adapter systems are loadable before the implementation work packages land.
  (let ((constructor (find-symbol name package)))
    (unless (and constructor (fboundp constructor))
      (error "~A:~A is required to run this conformance target." package name))
    (apply constructor arguments)))

(defun conformance-postgres-connection (url)
  (let* ((uri (quri:uri url))
         (host (quri:uri-host uri))
         (path (quri:uri-path uri))
         (userinfo (quri:uri-userinfo uri))
         (separator (position #\: userinfo)))
    (unless (and (member (quri:uri-scheme uri) '("postgres" "postgresql") :test #'equal)
                 host (plusp (length host)) path (> (length path) 1)
                 (null (quri:uri-query uri)) (null (quri:uri-fragment uri)))
      (error "CARTULARY_PG_URL must be a PostgreSQL URI with a host and database, without query or fragment."))
    (flet ((decode (component)
             ;; QURI's decoder treats plus as form-encoded space.
             (quri:url-decode (cl-ppcre:regex-replace-all "[+]" component "%2B"))))
      (append (list :host host :port (or (quri:uri-port uri) 5432)
                    :database (decode (subseq path 1)))
              (when userinfo (list :user (decode (subseq userinfo 0 separator))))
              (when separator (list :password (decode (subseq userinfo (1+ separator)))))))))

(defun make-conformance-backend ()
  (let ((name (uiop:getenv "BACKEND")))
    (cond ((or (null name) (string= name "memory"))
           (conformance-constructor :cartulary.memory "MAKE-MEMORY-BACKEND"))
          ((string= name "postgres")
           (let ((url (uiop:getenv "CARTULARY_PG_URL")))
             ;; Without a URL the adapter supplies the private service defaults
             ;; and accepts ordinary PG* environment overrides.
             (apply #'conformance-constructor :cartulary.postgres "MAKE-POSTGRES-BACKEND"
                    (when url (conformance-postgres-connection url)))))
          ((string= name "oxigraph")
           (conformance-constructor
            :cartulary.oxigraph "MAKE-OXIGRAPH-BACKEND"
            :url (or (uiop:getenv "CARTULARY_OXIGRAPH_URL")
                     "http://127.0.0.1:7878")))
          (t (error "Unknown BACKEND ~S. Use memory, postgres, or oxigraph." name)))))

;; External targets must be disposable. BACKEND-RESET clears the entire store.
(fiveam:def-fixture conformance-store ()
  (let ((backend (make-conformance-backend)))
    (unwind-protect
         (progn
           (backend-open backend)
           (backend-reset backend)
           (unwind-protect (&body)
             (backend-reset backend)))
      (backend-close backend))))

(defparameter *storage-conformance-time* "2026-12-06T12:00:00.000Z")

(defun conformance-changes (backend cluster-id version
                            &key cluster inserts upserts updates)
  (let ((changes (make-changeset :cluster-id cluster-id :expected-version version
                                 :agent-id "conformance" :cluster-record cluster)))
    (dolist (record inserts) (changeset-insert changes record))
    (dolist (record upserts) (changeset-upsert changes record))
    (dolist (update updates) (apply #'changeset-update changes update))
    (values (commit-changeset backend changes) (changeset-commit-id changes))))

(defun conformance-cluster (id &key (layer :general) imports)
  (make-cluster-instance :id id :layer-kind layer :imported-cluster-ids imports
                        :prefix "conformance" :description "Storage conformance fixture"
                        :created-at *storage-conformance-time*))

(defun conformance-event (cluster-id time &key (kind :tell))
  (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id
                        :kind kind :actor "conformance" :created-at time
                        :payload (json-object "reason" "conformance" "count" 2)))

(defun assert-conformance-records (expected actual)
  ;; Snapshots need not return rows in insertion order.
  (flet ((key (record) (format nil "~A ~A" (record-wire-name record) (record-sort-key record))))
    (fiveam:is (equal (sort (mapcar #'key expected) #'string<)
                      (sort (mapcar #'key actual) #'string<)))
    (dolist (record expected)
      (let* ((key (key record))
             (stored (find key actual :key #'key :test #'string=)))
        (fiveam:is (and stored (eq (type-of record) (type-of stored))
                        (string= (json-string (wire-form record))
                                 (json-string (wire-form stored))))
                   "~A should round trip." key)))))

(defun assert-conformance-snapshot (backend cluster commit &rest record-groups)
  (let* ((snapshot (load-cluster-snapshot backend (cluster-id cluster)))
         (expected (wire-form cluster)))
    (setf (gethash "version" expected) 1
          (gethash "last_commit" expected) commit)
    (fiveam:is (eq (type-of cluster) (type-of (snapshot-cluster snapshot))))
    (fiveam:is (string= (json-string expected)
                        (json-string (wire-form (snapshot-cluster snapshot)))))
    (assert-conformance-records (mapcan #'copy-list record-groups)
                                (snapshot-records snapshot))))

(defun conformance-catalog-records (cluster-id)
  (let* ((terminal (make-entity :cluster-id cluster-id :slug "terminal"
                                :canonical-name "Términal" :aliases '("Console" "TTY")
                                :summary "Interactive endpoint" :type-slug "terminal"
                                :meta-kind :concept :created-by "conformance"
                                :created-at *storage-conformance-time*))
         (channel (make-entity :cluster-id cluster-id :slug "channel" :stub-p t))
         (anchor (make-instance 'source-anchor :id (make-uuid-v7) :cluster-id cluster-id
                                              :anchor-key "rpc:terminal.attach" :kind :cli-schema
                                              :locator "hc-schema:0.1.22#/methods/13"
                                              :title "Attach to terminal"))
         (relation (make-instance 'fact :id (make-uuid-v7) :cluster-id cluster-id
                                        :subject (entity-qid terminal) :predicate "uses"
                                        :object (make-entity-object (entity-qid channel))
                                        :anchor-ids (list (source-anchor-id anchor))
                                        :confidence 0.625d0 :status :active
                                        :asserted-by "conformance" :source-ref "hc-schema:0.1.22"
                                        :created-at *storage-conformance-time*))
         (literal (make-instance 'fact :id (make-uuid-v7) :cluster-id cluster-id
                                       :subject (entity-qid terminal) :predicate "identity"
                                       :object (make-literal-object "Términal \"ID\"" :string)
                                       :confidence 0.75d0 :status :disputed
                                       :created-at *storage-conformance-time*))
         (support (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id relation)
                                                :support :rule :rule-name "derive-uses"
                                                :antecedents (list (fact-id literal))
                                                :detail (json-object "anchor" "rpc:terminal.attach")
                                                :created-at *storage-conformance-time*)))
    (list terminal channel anchor relation literal support)))

(defun conformance-catalog-upserts (cluster-id &key fact anchor)
  ;; With FACT supplied these use the same keys and replace the initial values.
  (list (make-instance 'schema-card :cluster-id cluster-id :type-slug "terminal"
                                    :parent-type-slug (if fact "endpoint" "device")
                                    :meta-kind :concept
                                    :expected-predicates (if fact '("identity" "uses") '("identity"))
                                    :updated-at *storage-conformance-time*)
        (make-instance 'predicate-def :cluster-id cluster-id :slug "uses"
                                       :cardinality (if fact :single :multi) :value-kind :entity
                                       :inverse-slug "used-by"
                                       :description (if fact "One channel" "Any channel"))
        (make-instance 'cq-resolution :cluster-id cluster-id :cq-code "CQ-CONFORMANCE"
                                       :status (if fact :answered :unanswered)
                                       :supporting-fact-ids (when fact (list (fact-id fact)))
                                       :source-anchor-keys (when anchor (list (source-anchor-anchor-key anchor)))
                                       :rationale (when fact "Terminal and channel are linked.")
                                       :updated-at *storage-conformance-time*)))

(defun ensure-conformance-cq-pack (backend)
  (let* ((name "storage-conformance")
         (id (make-uuid-v7))
         (question (make-instance 'competency-question :id id :domain-pack name
                                                       :cq-code "CQ-CONFORMANCE"
                                                       :question-text "Which channel does a terminal use?"
                                                       :required-meta-kinds '(:concept :relation)))
         (pack (make-instance 'competency-pack :name name :questions (list question)))
         (replacement (make-instance 'competency-question :id id :domain-pack name
                                                           :cq-code "CQ-CONFORMANCE"
                                                           :question-text "Which channel is linked to the terminal?"
                                                           :required-meta-kinds '(:concept :relation))))
    (ensure-competency-pack backend pack)
    (ensure-competency-pack backend pack)
    (ensure-competency-pack backend (make-instance 'competency-pack :name name
                                                                    :questions (list replacement)))
    ;; The core has no question query. Exercise direct readback where the
    ;; adapter exposes it, and use the same question key in the CQ resolution.
    (multiple-value-bind (reader status)
        (find-symbol "LIST-COMPETENCY-QUESTIONS" (symbol-package (class-name (class-of backend))))
      (when (and (eq status :external) (fboundp reader))
        (assert-conformance-records (list replacement) (funcall reader backend :pack name))))))

(defun conformance-synthesis-records (id left right)
  (let* ((target (make-entity :cluster-id id :slug "endpoint" :meta-kind :concept))
         (invariant (make-entity :cluster-id id :slug "endpoint-lifetime" :meta-kind :invariant))
         (alignment (make-instance 'alignment :id (make-uuid-v7) :synth-cluster-id id
                                              :left-qid left :right-qid right
                                              :alignment-rel :partial-analog
                                              :notes "Similar role, distinct owners."
                                              :asserted-by "conformance"
                                              :created-at *storage-conformance-time*))
         (profile (make-instance 'synthesis-profile :id (make-uuid-v7) :synth-cluster-id id
                                                    :profile-name "balanced" :active-p t
                                                    :source-weights '(("source/conformance" . 0.75d0)
                                                                      ("source/peer" . 0.25d0))
                                                    :design-axes (json-object "ownership" "explicit")
                                                    :created-at *storage-conformance-time*))
         (derivation (make-instance 'derivation :id (make-uuid-v7) :lineage-id (make-uuid-v7)
                                                :synth-cluster-id id
                                                :profile-id (synthesis-profile-id profile)
                                                :operator :adapt :source-qids (list left)
                                                :target-qids (list (entity-qid target))
                                                :added-invariant-qids (list (entity-qid invariant))
                                                :rationale "Keep ownership explicit."
                                                :created-by "conformance"
                                                :created-at *storage-conformance-time*)))
    (list target invariant alignment profile derivation)))

(fiveam:test storage-lifecycle-and-layer-enumeration
  (fiveam:with-fixture conformance-store ()
    (fiveam:is (null (list-cluster-records backend)))
    (fiveam:signals cluster-not-found (load-cluster-snapshot backend "conformance-missing"))
    (let* ((layers '((:general "conformance-general")
                     (:source-catalog "source/conformance")
                     (:synthesis "synth/conformance@rev1")
                     (:app-design "design/conformance")))
           (event (conformance-event "conformance-general" *storage-conformance-time*)))
      (dolist (entry layers)
        (destructuring-bind (layer id) entry
          (let ((cluster (conformance-cluster id :layer layer)))
            (multiple-value-bind (version commit)
                (conformance-changes backend id 0 :cluster cluster
                                    :inserts (when (eq layer :general) (list event)))
              (fiveam:is (= 1 version))
              (assert-conformance-snapshot backend cluster commit)))))
      (backend-open backend)
      (backend-open backend)
      (fiveam:is (equal (sort (mapcar #'second layers) #'string<)
                        (sort (mapcar #'cluster-id (list-cluster-records backend)) #'string<)))
      (dolist (entry layers)
        (destructuring-bind (layer id) entry
          (let ((clusters (list-cluster-records backend :layer layer)))
            (fiveam:is (equal (list id) (mapcar #'cluster-id clusters)))
            (fiveam:is (equal (list layer) (mapcar #'cluster-layer-kind clusters))))))
      (assert-conformance-records (list event) (list-events backend))
      (backend-reset backend)
      (fiveam:is (null (list-cluster-records backend)))
      (fiveam:is (null (list-events backend)))
      (fiveam:signals cluster-not-found (load-cluster-snapshot backend "conformance-general")))))

(fiveam:test storage-catalog-records-upserts-and-updates
  (fiveam:with-fixture conformance-store ()
    (ensure-conformance-cq-pack backend)
    (let* ((id "source/conformance")
           (cluster (conformance-cluster id :layer :source-catalog))
           (records (conformance-catalog-records id))
           (upserts (conformance-catalog-upserts id)))
      (destructuring-bind (terminal channel anchor relation literal support) records
        (declare (ignore terminal support))
        (multiple-value-bind (version commit)
            (conformance-changes backend id 0 :cluster cluster :inserts records :upserts upserts)
          (fiveam:is (= 1 version))
          (assert-conformance-snapshot backend cluster commit records upserts))
        (let* ((defined (make-entity :cluster-id id :slug "channel" :canonical-name "Channel"
                                     :type-slug "connection" :meta-kind :component
                                     :aliases '("Channel alias")))
               (replacement (conformance-catalog-upserts id :fact relation :anchor anchor))
               (reason "Covered by the documented transport contract."))
          (fiveam:is (= 2 (conformance-changes
                           backend id 1 :upserts replacement
                           :updates (list
                                     (list :entity-define :qid (entity-qid channel) :entity defined)
                                     (list :anchor-coverage :anchor-id (source-anchor-id anchor)
                                           :status :out-of-scope :rationale reason)
                                     (list :cluster-gate :cluster-id id :gate-status :ready)))))
          (let* ((snapshot (load-cluster-snapshot backend id))
                 (entity (find (entity-qid channel) (snapshot-entities snapshot)
                               :key #'entity-qid :test #'string=))
                 (stored-anchor (first (snapshot-anchors snapshot))))
            (fiveam:is (not (entity-stub-p entity)))
            (fiveam:is (string= "Channel" (entity-canonical-name entity)))
            (fiveam:is (string= "connection" (entity-type-slug entity)))
            (fiveam:is (eq :component (entity-meta-kind entity)))
            (fiveam:is (eq :out-of-scope (source-anchor-coverage-status stored-anchor)))
            (fiveam:is (string= reason (source-anchor-scope-rationale stored-anchor)))
            (fiveam:is (eq :ready (cluster-gate-status (snapshot-cluster snapshot))))
            (assert-conformance-records replacement
                                        (append (snapshot-schema-cards snapshot)
                                                (snapshot-predicate-defs snapshot)
                                                (snapshot-cq-resolutions snapshot)))))
        (loop for status in '(:retracted :disputed :active)
              for version from 2
              for retracted-at = (when (eq status :retracted) *storage-conformance-time*)
              for cause = (when retracted-at (fact-id literal))
              do (fiveam:is (= (1+ version) (conformance-changes
                                            backend id version
                                            :updates (list (list :fact-status :fact-id (fact-id relation)
                                                                 :status status :retracted-at retracted-at
                                                                 :cause cause)))))
                 (let ((stored (find (fact-id relation)
                                     (snapshot-facts (load-cluster-snapshot backend id))
                                     :key #'fact-id :test #'string=)))
                   (fiveam:is (eq status (fact-status stored)))
                   (fiveam:is (equal retracted-at (fact-retracted-at stored)))
                   (fiveam:is (equal cause (fact-retraction-cause stored)))))
        (fiveam:is (= 6 (conformance-changes
                         backend id 5
                         :updates (list (list :entity-aliases :qid (entity-qid channel)
                                              :aliases '("Transport"))))))
        (let* ((snapshot (load-cluster-snapshot backend id))
               (entity (find (entity-qid channel) (snapshot-entities snapshot)
                             :key #'entity-qid :test #'string=)))
          (fiveam:is (equal '("Transport") (entity-aliases entity)))
          (fiveam:is (string= "Channel" (entity-canonical-name entity)))
          (fiveam:is (= 6 (snapshot-version snapshot))))))))

(fiveam:test storage-synthesis-records-and-updates
  (fiveam:with-fixture conformance-store ()
    (let* ((sources '("source/conformance" "source/peer"))
           (endpoints (loop for id in sources
                            for entity = (make-entity :cluster-id id :slug "terminal")
                            do (conformance-changes backend id 0
                                                    :cluster (conformance-cluster id :layer :source-catalog)
                                                    :inserts (list entity))
                            collect (entity-qid entity)))
           (id "synth/conformance@rev1")
           (cluster (conformance-cluster id :layer :synthesis :imports sources))
           (records (apply #'conformance-synthesis-records id endpoints))
           (profile (fourth records))
           (derivation (fifth records)))
      (multiple-value-bind (version commit)
          (conformance-changes backend id 0 :cluster cluster :inserts records)
        (fiveam:is (= 1 version))
        (assert-conformance-snapshot backend cluster commit records))
      (fiveam:is (= 2 (conformance-changes
                       backend id 1
                       :updates (list (list :derivation-status :derivation-id (derivation-id derivation)
                                            :status :superseded)
                                      (list :profile-active :profile-id (synthesis-profile-id profile)
                                            :active nil)))))
      (let* ((snapshot (load-cluster-snapshot backend id))
             (stored-derivation (first (snapshot-derivations snapshot))))
        (fiveam:is (equal (derivation-lineage-id derivation) (derivation-lineage-id stored-derivation)))
        (fiveam:is (eq :superseded (derivation-status stored-derivation)))
        (fiveam:is (not (synthesis-profile-active-p (first (snapshot-profiles snapshot)))))))))

(fiveam:test storage-rejects-stale-commit-atomically
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-cas")
           (cluster (conformance-cluster id))
           (entity (make-entity :cluster-id id :slug "existing" :aliases '("Baseline")))
           (new-entity (make-entity :cluster-id id :slug "stale-insert"))
           (new-event (conformance-event id *storage-conformance-time*)))
      (fiveam:is (= 1 (conformance-changes backend id 0 :cluster cluster :inserts (list entity))))
      (fiveam:is (= 2 (conformance-changes backend id 1 :upserts
                                           (list (make-instance 'schema-card :cluster-id id
                                                                             :type-slug "unit")))))
      (let* ((current (load-cluster-snapshot backend id))
             (before (snapshot->jsonl-string current))
             (condition
               (handler-case
                   (progn
                     (conformance-changes backend id 1 :inserts (list new-entity new-event)
                                         :upserts (list (make-instance 'schema-card :cluster-id id
                                                                                   :type-slug "unit"
                                                                                   :meta-kind :scenario))
                                         :updates (list (list :entity-aliases :qid (entity-qid entity)
                                                              :aliases '("Stale"))))
                     nil)
                 (stale-cluster-version (error) error))))
        (fiveam:is (= 2 (snapshot-version current)))
        (fiveam:is (typep condition 'stale-cluster-version))
        (when condition
          (fiveam:is (eql 1 (stale-cluster-version-expected condition)))
          (fiveam:is (eql 2 (stale-cluster-version-actual condition))))
        (fiveam:is (string= before (snapshot->jsonl-string (load-cluster-snapshot backend id))))
        (fiveam:is (null (list-events backend :cluster-id id)))
        (fiveam:is (= 3 (conformance-changes backend id 2 :inserts (list new-entity new-event))))))))

(fiveam:test storage-event-filtering
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-events")
           (other "conformance-other")
           (early (conformance-event id "2026-12-06T12:00:01.000Z" :kind :cluster-created))
           (middle (conformance-event other "2026-12-06T12:00:02.000Z"))
           (late (conformance-event id "2026-12-06T12:00:03.000Z" :kind :untell)))
      (conformance-changes backend id 0 :cluster (conformance-cluster id) :inserts (list late early))
      (conformance-changes backend other 0 :cluster (conformance-cluster other) :inserts (list middle))
      (assert-conformance-records (list early middle late) (list-events backend))
      (flet ((ids (events) (mapcar #'event-id events)))
        (fiveam:is (equal (ids (list early middle late)) (ids (list-events backend))))
        (fiveam:is (equal (ids (list middle late))
                          (ids (list-events backend :since (event-created-at early)))))
        (fiveam:is (equal (ids (list early late))
                          (ids (list-events backend :cluster-id id))))
        (fiveam:is (equal (ids (list middle)) (ids (list-events backend :limit 1
                                                                           :since (event-created-at early)))))
        (fiveam:is (equal (ids (list late)) (ids (list-events backend :since (event-created-at early)
                                                                                    :cluster-id id :limit 1))))))))

(defun conformance-vector (offset)
  (let ((vector (make-array 384 :element-type 'single-float :initial-element 0f0)))
    (setf (aref vector offset) 0.25f0 (aref vector 383) -0.5f0)
    vector))

(fiveam:test storage-vector-round-trip
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-vectors")
           (a (make-entity :cluster-id id :slug "alpha"))
           (b (make-entity :cluster-id id :slug "beta"))
           (model "conformance-384")
           (rows (list (list (entity-qid b) "text-beta" (conformance-vector 17))
                       (list (entity-qid a) "text-alpha" (conformance-vector 0)))))
      (conformance-changes backend id 0 :cluster (conformance-cluster id) :inserts (list a b))
      (store-entity-vectors backend id model rows)
      (store-entity-vectors backend id "other-model"
                            (list (list (entity-qid b) "other-beta" (conformance-vector 17))))
      (multiple-value-bind (qids matrix hashes) (load-entity-vectors backend id model)
        (fiveam:is (= (length qids) (length hashes)))
        (fiveam:is (equal (list (entity-qid a) (entity-qid b)) (sort (map 'list #'identity qids) #'string<)))
        (fiveam:is (typep matrix '(simple-array single-float (768))))
        (dolist (row rows)
          (destructuring-bind (qid hash vector) row
            (let ((index (position qid qids :test #'string=)))
              (fiveam:is (and index (< index (length hashes)) (equal hash (elt hashes index))))
              (fiveam:is (and index (typep matrix '(simple-array single-float (768)))
                              (loop for value across vector
                                    for offset from (* 384 index)
                                    always (< (abs (- value (aref matrix offset))) 1e-6))))))))
      (multiple-value-bind (qids matrix hashes) (load-entity-vectors backend id "other-model")
        (fiveam:is (equal '("other-beta") (coerce hashes 'list)))
        (fiveam:is (equal (list (entity-qid b)) (coerce qids 'list)))
        (fiveam:is (typep matrix '(simple-array single-float (384)))))
      (fiveam:is (= 1 (snapshot-version (load-cluster-snapshot backend id)))))))

(defun conformance-export (backend id format &key (include-justifications t))
  (with-output-to-string (stream)
    (export-cluster backend id format stream :include-justifications include-justifications)))

(fiveam:test storage-export-determinism
  (fiveam:with-fixture conformance-store ()
    (let* ((id "source/conformance")
           (records (conformance-catalog-records id)))
      (conformance-changes backend id 0 :cluster (conformance-cluster id :layer :source-catalog)
                          :inserts records)
      (let ((jsonl (conformance-export backend id :jsonl))
            (jsonl-no-just (conformance-export backend id :jsonl :include-justifications nil))
            (snapshot (load-cluster-snapshot backend id))
            (snapshot-no-just (load-cluster-snapshot backend id :include-justifications nil)))
        (fiveam:is (plusp (length jsonl)))
        (fiveam:is (string= jsonl (conformance-export backend id :jsonl)))
        (assert-conformance-records records (snapshot-records (jsonl->snapshot jsonl)))
        (fiveam:is (= 1 (length (snapshot-justifications snapshot))))
        (fiveam:is (null (snapshot-justifications snapshot-no-just)))
        (fiveam:is (string= jsonl-no-just (snapshot->jsonl-string snapshot :include-justifications nil)))
        (fiveam:is (null (snapshot-justifications (jsonl->snapshot jsonl-no-just))))
        (assert-conformance-records (remove-if (lambda (r) (typep r 'justification)) records)
                                    (snapshot-records snapshot-no-just))
        ;; The Oxigraph codec can supply TriG export even for other stores.
        (with-output-to-string (stream)
          (when (or (equal (uiop:getenv "BACKEND") "oxigraph")
                    (compute-applicable-methods #'write-snapshot (list :trig snapshot stream)))
            (let ((trig (conformance-export backend id :trig)))
              (fiveam:is (plusp (length trig)))
              (fiveam:is (string= trig (conformance-export backend id :trig))))))))))

(fiveam:test storage-absent-object-round-trip
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-absent")
           (cluster (conformance-cluster id :layer :general))
           (entity (make-entity :cluster-id id :slug "goblin" :canonical-name "Goblin"))
           (absent-fact (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                             :subject (entity-qid entity)
                                             :predicate "resistant-to"
                                             :object (make-absent-object)
                                             :status :active
                                             :asserted-by "conformance"
                                             :source-ref "bestiary"
                                             :created-at *storage-conformance-time*)))
      (multiple-value-bind (version commit)
          (conformance-changes backend id 0 :cluster cluster :inserts (list entity absent-fact))
        (fiveam:is (= 1 version))
        (assert-conformance-snapshot backend cluster commit (list entity absent-fact)))
      (let* ((snapshot (load-cluster-snapshot backend id))
             (stored (first (snapshot-facts snapshot))))
        (fiveam:is (absent-object-p (fact-object stored)))
        (fiveam:is (string= "{\"absent\":true}"
                            (json-string (gethash "object" (wire-form stored)))))
        ;; Verify Postgres row codec encodes (:absent) into object_literal with NULL object_qid
        ;; and decodes it back to (:absent) with zero schema changes.
        (let ((pg-row (cartulary.postgres::encode-row absent-fact id)))
          (fiveam:is (not (nth-value 1 (gethash "object_qid" pg-row))))
          (fiveam:is (string= "{\"absent\":true}" (json-string (gethash "object_literal" pg-row))))
          (fiveam:is (absent-object-p
                      (cartulary.postgres::literal-column (json-string (gethash "object_literal" pg-row))))))
        ;; Verify Oxigraph quad codec roundtrips (:absent) via sentinel IRI urn:cartulary:v:absent.
        (let* ((quads (append (record-quads (snapshot-cluster snapshot) (snapshot-cluster snapshot))
                              (record-quads entity (snapshot-cluster snapshot))
                              (record-quads absent-fact (snapshot-cluster snapshot))))
               (decoded (cartulary.oxigraph::decode-records quads id))
               (decoded-fact (find (fact-id absent-fact)
                                   (remove-if-not (lambda (r) (typep r 'fact)) decoded)
                                   :key #'fact-id :test #'string=)))
          (fiveam:is (and decoded-fact (absent-object-p (fact-object decoded-fact)))))))))

(fiveam:test storage-rich-predicate-def-and-justification-detail
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-wave-a")
           (cluster (conformance-cluster id :layer :general))
           (entity (make-entity :cluster-id id :slug "device-1" :canonical-name "Device 1" :type-slug "device"))
           (fact (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                      :subject (entity-qid entity) :predicate "serial"
                                      :object (make-literal-object "SN-100" :string)
                                      :asserted-by "conformance" :source-ref "spec:1"
                                      :created-at *storage-conformance-time*))
           (just (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id fact)
                                               :support :source
                                               :detail (json-object "source_ref" "spec:1" "asserted_by" "conformance")
                                               :created-at *storage-conformance-time*))
           (pdef-lit (make-instance 'predicate-def :cluster-id id :slug "serial"
                                                   :cardinality :single :value-kind :literal
                                                   :description "Unique serial"
                                                   :literal-datatype :string
                                                   :domain-types '("device")
                                                   :allowed-values '("SN-100" "SN-200")
                                                   :unique-p t :read-only-p t
                                                   :default-value "SN-100"))
           (pdef-ent (make-instance 'predicate-def :cluster-id id :slug "hosted-on"
                                                   :cardinality :multi :value-kind :entity
                                                   :inverse-slug "hosts"
                                                   :domain-types '("service")
                                                   :range-types '("host" "vm")
                                                   :unique-p nil :read-only-p nil)))
      (fiveam:is (= 1 (conformance-changes backend id 0 :cluster cluster
                                           :inserts (list entity fact just)
                                           :upserts (list pdef-lit pdef-ent))))
      ;; Re-open backend to verify DDL idempotency (ALTER TABLE ADD COLUMN IF NOT EXISTS / indexes).
      (backend-close backend)
      (backend-open backend)
      (let* ((snap (load-cluster-snapshot backend id))
             (stored-lit (find "serial" (snapshot-predicate-defs snap) :key #'predicate-def-slug :test #'string=))
             (stored-ent (find "hosted-on" (snapshot-predicate-defs snap) :key #'predicate-def-slug :test #'string=)))
        (fiveam:is (eq :string (predicate-def-literal-datatype stored-lit)))
        (fiveam:is (equal '("device") (predicate-def-domain-types stored-lit)))
        (fiveam:is (equal '("SN-100" "SN-200") (predicate-def-allowed-values stored-lit)))
        (fiveam:is-true (predicate-def-unique-p stored-lit))
        (fiveam:is-true (predicate-def-read-only-p stored-lit))
        (fiveam:is (equal "SN-100" (predicate-def-default-value stored-lit)))
        (fiveam:is (equal '("host" "vm") (predicate-def-range-types stored-ent)))
        (fiveam:is (null (predicate-def-unique-p stored-ent)))
        (assert-conformance-records (list pdef-lit pdef-ent) (snapshot-predicate-defs snap)))
      ;; Update justification.detail via :justification-detail and verify round-trip.
      (let ((disabled-detail (json-object "source_ref" "spec:1" "asserted_by" "conformance"
                                          "disabled" t "disabled_reason" "revoked"
                                          "disabled_by" "auditor" "disabled_at" *storage-conformance-time*)))
        (fiveam:is (= 2 (conformance-changes backend id 1
                                             :updates (list (list :justification-detail
                                                                  :justification-id (justification-id just)
                                                                  :detail disabled-detail)))))
        (let* ((snap (load-cluster-snapshot backend id))
               (stored-just (first (snapshot-justifications snap))))
          (fiveam:is (justification-disabled-p stored-just))
          (fiveam:is (equal "revoked" (gethash "disabled_reason" (justification-detail stored-just))))
          (fiveam:is (equal "auditor" (gethash "disabled_by" (justification-detail stored-just)))))))))

(fiveam:test replace-cluster-snapshot-and-import-round-trip
  (fiveam:with-fixture conformance-store ()
    (let* ((kb (cartulary.engine:make-kb :backend backend))
           (snap (pillar-a4-rich-snapshot))
           (orig-jsonl (snapshot->jsonl-string snap)))
      ;; 1. Import into brand-new cluster with exact same ID -> lossless byte-identical round-trip
      (let ((res (import-cluster kb "nh-test" orig-jsonl :if-exists :error :agent-id "importer")))
        (fiveam:is (equal "nh-test" (cluster-id (getf res :cluster))))
        (fiveam:is (= 5 (gethash "entities" (getf res :imported-counts))))
        (fiveam:is (= 10 (gethash "facts" (getf res :imported-counts))))
        (fiveam:is (= 6 (gethash "justifications" (getf res :imported-counts))))
        (fiveam:is (= 5 (gethash "schema_cards" (getf res :imported-counts))))
        (fiveam:is (= 9 (gethash "predicate_defs" (getf res :imported-counts))))
        (fiveam:is (= 2 (gethash "anchors" (getf res :imported-counts)))))
      (fiveam:is (string= orig-jsonl (cartulary.engine:export-cluster-text kb "nh-test" :jsonl))
                 "Import into same cluster ID preserves JSONL byte-for-byte")
      ;; 2. if_exists=:error rejects existing cluster
      (signals-validation ("cluster")
        (import-cluster kb "nh-test" orig-jsonl :if-exists :error :agent-id "importer"))
      ;; 3. Import into a DIFFERENT cluster ID on the same backend (tests UUID & QID remapping in Postgres!)
      (let ((clone-res (import-cluster kb "nh-clone" orig-jsonl :if-exists :error :agent-id "importer")))
        (fiveam:is (equal "nh-clone" (cluster-id (getf clone-res :cluster))))
        (fiveam:is (= 5 (gethash "entities" (getf clone-res :imported-counts))))
        (fiveam:is (= 10 (gethash "facts" (getf clone-res :imported-counts))))
        (fiveam:is (= 6 (gethash "justifications" (getf clone-res :imported-counts))))
        (fiveam:is (= 5 (gethash "schema_cards" (getf clone-res :imported-counts))))
        (fiveam:is (= 9 (gethash "predicate_defs" (getf clone-res :imported-counts))))
        (fiveam:is (= 2 (gethash "anchors" (getf clone-res :imported-counts)))))
      ;; Verify queries work on cloned cluster and re-export -> re-import into clone with :replace is lossless
      (let* ((clone-jsonl (cartulary.engine:export-cluster-text kb "nh-clone" :jsonl))
             (clone-snap (jsonl->snapshot clone-jsonl)))
        (fiveam:is (every (lambda (e) (equal "nh-clone" (entity-cluster-id e))) (snapshot-entities clone-snap)))
        (fiveam:is (= 1 (getf (ask kb "nh-clone" (list :subject "silver-scales" :predicate "grants-intrinsic")) :total)))
        ;; Replace nh-test with a smaller snapshot -> verify old records are completely gone!
        (let* ((small-cluster (make-cluster-instance :layer-kind :general :id "nh-test" :version 1 :description "Replaced"))
               (small-ent (make-entity :cluster-id "nh-test" :slug "only-one" :canonical-name "Only One"))
               (small-snap (make-cluster-snapshot :cluster small-cluster :entities (list small-ent)))
               (small-jsonl (snapshot->jsonl-string small-snap)))
          (let ((rep (import-cluster kb "nh-test" small-jsonl :if-exists :replace :agent-id "importer")))
            (fiveam:is (= 1 (gethash "entities" (getf rep :imported-counts))))
            (fiveam:is (= 0 (gethash "facts" (getf rep :imported-counts)))))
          (fiveam:is (string= small-jsonl (cartulary.engine:export-cluster-text kb "nh-test" :jsonl)))
          (fiveam:is (zerop (getf (ask kb "nh-test" (list)) :total))))))))

(fiveam:test storage-rules-and-out-antecedents-round-trip
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-wave-b")
           (cluster (conformance-cluster id :layer :general))
           (e1 (make-entity :cluster-id id :slug "tweety" :canonical-name "Tweety" :type-slug "bird"))
           (f-bird (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                        :subject (entity-qid e1) :predicate "is-bird"
                                        :object (make-literal-object t :boolean)
                                        :created-at *storage-conformance-time*))
           (f-peng (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                        :subject (entity-qid e1) :predicate "is-penguin"
                                        :object (make-literal-object t :boolean)
                                        :status :retracted :created-at *storage-conformance-time*))
           (f-fly (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                       :subject (entity-qid e1) :predicate "can-fly"
                                       :object (make-literal-object t :boolean)
                                       :created-at *storage-conformance-time*))
           (just-def (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id f-fly)
                                                   :support :rule :rule-name "birds-fly"
                                                   :antecedents (list (fact-id f-bird))
                                                   :out-antecedents (list (fact-id f-peng))
                                                   :created-at *storage-conformance-time*))
           (rule-bw (make-instance 'rule :cluster-id id :name "ancestor-rule"
                                         :direction :backward :importance 10
                                         :body (j "{'and':[{'subject':'?x','predicate':'parent','object':'?y'},{'subject':'?y','predicate':'ancestor','object':'?z'}]}")
                                         :head (j "{'subject':'?x','predicate':'ancestor','object':'?z'}")
                                         :enabled-p t :description "Transitive ancestor"
                                         :created-by "conformance" :created-at *storage-conformance-time*))
           (rule-fw (make-instance 'rule :cluster-id id :name "birds-fly"
                                         :direction :forward :importance 2.5d0
                                         :body (j "{'and':[{'subject':'?x','predicate':'is-bird','object':{'literal':true}},{'not':[{'subject':'?x','predicate':'is-penguin','object':{'literal':true}}]}]}")
                                         :head (j "{'subject':'?x','predicate':'can-fly','object':{'literal':true}}")
                                         :enabled-p t :created-by "conformance"
                                         :created-at *storage-conformance-time*)))
      (fiveam:is (= 1 (conformance-changes backend id 0 :cluster cluster
                                           :inserts (list e1 f-bird f-peng f-fly just-def)
                                           :upserts (list rule-bw rule-fw))))
      ;; Re-open backend to verify idempotent DDL (rules table + out_antecedents ALTER TABLE)
      (backend-close backend)
      (backend-open backend)
      (let* ((snap (load-cluster-snapshot backend id))
             (stored-just (first (snapshot-justifications snap)))
             (stored-bw (find "ancestor-rule" (snapshot-rules snap) :key #'rule-name :test #'string=))
             (stored-fw (find "birds-fly" (snapshot-rules snap) :key #'rule-name :test #'string=)))
        (fiveam:is (equal (list (fact-id f-peng)) (justification-out-antecedents stored-just)))
        (fiveam:is (= 2 (length (snapshot-rules snap))))
        (fiveam:is (eq :backward (rule-direction stored-bw)))
        (fiveam:is (= 10 (rule-importance stored-bw)))
        (fiveam:is (eq :forward (rule-direction stored-fw)))
        (fiveam:is (= 2.5d0 (rule-importance stored-fw)))
        (assert-conformance-records (list rule-bw rule-fw) (snapshot-rules snap)))
      ;; Upsert existing rule (disable & change importance) and delete the other rule via :rule-delete
      (let ((updated-bw (make-instance 'rule :cluster-id id :name "ancestor-rule"
                                             :direction :backward :importance 20
                                             :body (rule-body rule-bw) :head (rule-head rule-bw)
                                             :enabled-p nil :description "Updated"
                                             :created-by "conformance" :created-at *storage-conformance-time*)))
        (fiveam:is (= 2 (conformance-changes backend id 1
                                             :upserts (list updated-bw)
                                             :updates (list (list :rule-delete :cluster-id id :name "birds-fly")))))
        (let* ((snap2 (load-cluster-snapshot backend id))
               (stored-bw (first (snapshot-rules snap2))))
          (fiveam:is (= 1 (length (snapshot-rules snap2))))
          (fiveam:is (string= "ancestor-rule" (rule-name stored-bw)))
          (fiveam:is (= 20 (rule-importance stored-bw)))
          (fiveam:is (null (rule-enabled-p stored-bw))))))))

(fiveam:test storage-wave-c-tombstone-rename-multiparent-and-statice-roundtrip
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-wave-c")
           (cluster (conformance-cluster id :layer :general))
           (e-old (make-entity :cluster-id id :slug "old-node" :canonical-name "Old Node"
                               :aliases '("legacy") :type-slug "hybrid"))
           (e-peer (make-entity :cluster-id id :slug "peer-node" :canonical-name "Peer Node"
                                :type-slug "base-a"))
           (e-inv (make-entity :cluster-id id :slug "inv-1" :canonical-name "Invariant 1"
                               :meta-kind :invariant))
           (sc-a (make-instance 'schema-card :cluster-id id :type-slug "base-a"
                                             :expected-predicates '("p-a")
                                             :updated-at *storage-conformance-time*))
           (sc-b (make-instance 'schema-card :cluster-id id :type-slug "base-b"
                                             :expected-predicates '("p-b")
                                             :updated-at *storage-conformance-time*))
           (sc-h (make-instance 'schema-card :cluster-id id :type-slug "hybrid"
                                             :parent-type-slug "base-a"
                                             :parent-type-slugs '("base-a" "base-b")
                                             :expected-predicates '("links")
                                             :updated-at *storage-conformance-time*))
           (f-subj (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                        :subject (entity-qid e-old) :predicate "links"
                                        :object (make-entity-object (entity-qid e-peer))
                                        :source-ref "s1" :created-at *storage-conformance-time*))
           (f-obj (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                       :subject (entity-qid e-peer) :predicate "depends-on"
                                       :object (make-entity-object (entity-qid e-old))
                                       :source-ref "s1" :created-at *storage-conformance-time*))
           (f-ret (make-instance 'fact :id (make-uuid-v7) :cluster-id id
                                       :subject (entity-qid e-old) :predicate "old-note"
                                       :object (make-literal-object "historical" :string)
                                       :status :retracted :retracted-at *storage-conformance-time*
                                       :source-ref "s0" :created-at *storage-conformance-time*))
           (al (make-instance 'alignment :id (make-uuid-v7) :synth-cluster-id id
                                         :left-qid (entity-qid e-old) :right-qid (entity-qid e-peer)
                                         :alignment-rel :partial-analog
                                         :distinguishing-invariant-qids (list (entity-qid e-old) (entity-qid e-inv))
                                         :notes "rename check" :created-at *storage-conformance-time*)))
      (fiveam:is (= 1 (conformance-changes backend id 0 :cluster cluster
                                           :inserts (list e-old e-peer e-inv f-subj f-obj f-ret al)
                                           :upserts (list sc-a sc-b sc-h))))
      ;; Re-open backend to verify idempotent DDL (tombstoned + parent_type_slugs ALTER TABLE)
      (backend-close backend)
      (backend-open backend)
      (let* ((snap (load-cluster-snapshot backend id))
             (stored-h (find "hybrid" (snapshot-schema-cards snap) :key #'schema-card-type-slug :test #'string=)))
        (fiveam:is (equal '("base-a" "base-b") (schema-card-parent-type-slugs stored-h)))
        (fiveam:is (null (entity-tombstoned-p (find (entity-qid e-old) (snapshot-entities snap)
                                                    :key #'entity-qid :test #'string=)))))
      ;; Atomic :entity-rename cascade across entity, live/retracted facts, and alignments
      (let ((new-qid (make-qid id "new-node")))
        (fiveam:is (= 2 (conformance-changes
                         backend id 1
                         :updates (list (list :entity-rename
                                              :old-qid (entity-qid e-old)
                                              :new-qid new-qid
                                              :new-slug "new-node"
                                              :aliases '("legacy" "old-node"))))))
        (let* ((snap2 (load-cluster-snapshot backend id))
               (renamed (find new-qid (snapshot-entities snap2) :key #'entity-qid :test #'string=))
               (old-gone (find (entity-qid e-old) (snapshot-entities snap2) :key #'entity-qid :test #'string=))
               (sf-subj (find (fact-id f-subj) (snapshot-facts snap2) :key #'fact-id :test #'string=))
               (sf-obj (find (fact-id f-obj) (snapshot-facts snap2) :key #'fact-id :test #'string=))
               (sf-ret (find (fact-id f-ret) (snapshot-facts snap2) :key #'fact-id :test #'string=))
               (sal (first (snapshot-alignments snap2))))
          (fiveam:is (null old-gone))
          (fiveam:is (not (null renamed)))
          (fiveam:is (string= "new-node" (entity-slug renamed)))
          (fiveam:is (equal '("legacy" "old-node") (entity-aliases renamed)))
          (fiveam:is (string= new-qid (fact-subject sf-subj)))
          (fiveam:is (string= new-qid (object-qid (fact-object sf-obj))))
          (fiveam:is (string= new-qid (fact-subject sf-ret)))
          (fiveam:is (string= new-qid (alignment-left-qid sal)))
          (fiveam:is (equal (list new-qid (entity-qid e-inv)) (alignment-distinguishing-invariant-qids sal))))
        ;; Atomic :entity-tombstone persists across reload
        (fiveam:is (= 3 (conformance-changes
                         backend id 2
                         :updates (list (list :entity-tombstone :qid new-qid :tombstoned t)))))
        (let* ((snap3 (load-cluster-snapshot backend id))
               (tomb (find new-qid (snapshot-entities snap3) :key #'entity-qid :test #'string=)))
          (fiveam:is (eq t (entity-tombstoned-p tomb))))
        ;; Round-trip Statice dump export -> import into a fresh cluster across all 3 backends
        (let* ((kb (cartulary.engine:make-kb :backend backend))
               (statice-dump (cartulary.engine:export-cluster-text kb id :statice :profile :reified-466 :status :active))
               (imported (import-cluster kb "conformance-wave-c-statice" statice-dump
                                         :format :statice-dump :if-exists :error :agent-id "importer"))
               (restored (load-cluster-snapshot backend "conformance-wave-c-statice")))
          (fiveam:is (= 3 (gethash "entities" (getf imported :imported-counts))))
          (fiveam:is (= 2 (gethash "facts" (getf imported :imported-counts))))
          (fiveam:is (= 3 (length (snapshot-entities restored))))
          (fiveam:is (= 2 (length (snapshot-facts restored))))
          (fiveam:is (find "conformance-wave-c-statice#new-node" (snapshot-entities restored)
                           :key #'entity-qid :test #'string=)))))))

(fiveam:test phase1c-backend-parity-and-atomicity
  (fiveam:with-fixture conformance-store ()
    (let* ((id "conformance-p1c")
           (cluster (make-cluster-instance :layer-kind :general :id id :description "p1c"
                                           :created-at "2026-12-09T20:00:00.000Z"))
           (e1 (make-entity :cluster-id id :slug "zeta" :canonical-name "Zeta"))
           (e2 (make-entity :cluster-id id :slug "alpha" :canonical-name "Alpha"))
           (a1 (make-instance 'source-anchor :id "01a24a3d-4a32-7000-8000-00000000e001"
                                             :cluster-id id :anchor-key "sec:1"
                                             :kind :manual-section :locator "manual:1"))
           (f-hv (make-instance 'fact :id "01a24a3d-4a32-7000-8000-00000000e002"
                                      :cluster-id id :subject (entity-qid e1) :predicate "verified-rel"
                                      :object (make-entity-object (entity-qid e2))
                                      :status :human-verified :source-ref "human"))
           (ev1 (make-instance 'event :id "01a24a3d-4a32-7000-8000-00000000e003"
                                      :cluster-id id :kind :cluster-created :actor "tester"
                                      :created-at "2026-12-09T20:00:01.000Z"
                                      :payload (json-object "note" "keep-me"))))
      ;; Initial commit
      (fiveam:is (= 1 (conformance-changes backend id 0 :cluster cluster
                                           :inserts (list e1 e2 a1 f-hv ev1))))
      ;; 1. Deterministic ordering on load-cluster-snapshot (alpha before zeta)
      (let* ((snap (load-cluster-snapshot backend id))
             (qids (mapcar #'entity-qid (snapshot-entities snap))))
        (fiveam:is (equal (list (entity-qid e2) (entity-qid e1)) qids))
        (fiveam:is (eq :human-verified (fact-status (first (snapshot-facts snap))))))
      ;; 2. Reject layer_kind mutation on cluster update across all 3 backends
      (let ((wrong-layer (make-cluster-instance :layer-kind :source-catalog :id id :description "changed")))
        (signals-validation ("layer_kind")
          (conformance-changes backend id 1 :cluster wrong-layer)))
      ;; 3. Missing record updates map to proper not-found subclasses across all 3 backends
      (fiveam:is (eq :fact-not-found
                     (handler-case
                         (conformance-changes backend id 1
                                              :updates (list (list :fact-status
                                                                   :fact-id "01a24a3d-4a32-7000-8000-00000000e999"
                                                                   :status :retracted)))
                       (fact-not-found () :fact-not-found))))
      (fiveam:is (eq :entity-not-found
                     (handler-case
                         (conformance-changes backend id 1
                                              :updates (list (list :entity-tombstone
                                                                   :qid (make-qid id "ghost")
                                                                   :tombstoned t)))
                       (entity-not-found () :entity-not-found))))
      (fiveam:is (eq :not-found
                     (handler-case
                         (conformance-changes backend id 1
                                              :updates (list (list :anchor-coverage
                                                                   :anchor-id "01a24a3d-4a32-7000-8000-00000000e998"
                                                                   :status :cataloged)))
                       (not-found () :not-found))))
      ;; 4. O(1) anchor-coverage update works cleanly
      (fiveam:is (= 2 (conformance-changes backend id 1
                                           :updates (list (list :anchor-coverage
                                                                :anchor-id (source-anchor-id a1)
                                                                :status :cataloged)))))
      ;; 5. list-cluster-records validates :layer; list-events validates :limit
      (signals-validation ("layer") (list-cluster-records backend :layer :bogus-layer))
      (signals-validation ("limit") (list-events backend :cluster-id id :limit -1))
      ;; 6. ensure-competency-pack returns pack
      (let* ((q (make-instance 'competency-question :id "01a24a3d-4a32-7000-8000-00000000e010"
                                                    :domain-pack "p1c-pack" :cq-code "P1C-1"
                                                    :question-text "Parity check?" :required-meta-kinds '(:concept)))
             (pack (make-instance 'competency-pack :name "p1c-pack" :questions (list q))))
        (fiveam:is (eq pack (ensure-competency-pack backend pack))))
      ;; 7. store-entity-vectors returns count, rejects bad vector with validation-error, and :entity-rename drops old QID vector!
      (let ((vec (make-array 384 :element-type 'single-float :initial-element 0.25f0)))
        (fiveam:is (= 1 (store-entity-vectors backend id "m1" (list (list (entity-qid e1) "h1" vec)))))
        (signals-validation ("embedding")
          (store-entity-vectors backend id "m1" (list (list (entity-qid e1) "h1" #(1.0 2.0)))))
        (let ((new-qid (make-qid id "zeta-renamed")))
          (fiveam:is (= 3 (conformance-changes
                           backend id 2
                           :updates (list (list :entity-rename
                                                :old-qid (entity-qid e1) :new-qid new-qid
                                                :new-slug "zeta-renamed" :aliases '("zeta"))))))
          (multiple-value-bind (vqids vmat vhashes) (load-entity-vectors backend id "m1")
            (declare (ignore vmat vhashes))
            (fiveam:is (not (member (entity-qid e1) vqids :test #'string=))
                       "Old QID vector must be dropped on :entity-rename"))))
      ;; 8. replace-cluster-snapshot preserves review_events AND rejects orphan justifications!
      (let* ((bad-cluster (make-cluster-instance :layer-kind :general :id id :version 4))
             (orphan-j (make-instance 'justification :id "01a24a3d-4a32-7000-8000-00000000e099"
                                                     :fact-id "01a24a3d-4a32-7000-8000-00000000e098"
                                                     :support :source))
             (bad-snap (make-cluster-snapshot :cluster bad-cluster :justifications (list orphan-j))))
        (fiveam:is (eq :backend-error
                       (handler-case (replace-cluster-snapshot backend id bad-snap :if-exists :replace)
                         (backend-error () :backend-error)))))
      (let* ((fresh-cluster (make-cluster-instance :layer-kind :general :id id :version 5))
             (fresh-snap (make-cluster-snapshot :cluster fresh-cluster :entities (list e2))))
        (fiveam:is (= 5 (replace-cluster-snapshot backend id fresh-snap :if-exists :replace)))
        (let ((events (list-events backend :cluster-id id)))
          (fiveam:is (find (event-id ev1) events :key #'event-id :test #'string=)
                     "replace-cluster-snapshot must preserve existing review_events"))))))
