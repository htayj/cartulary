(in-package #:cartulary.tests)

(fiveam:def-suite inference :in cartulary)
(fiveam:in-suite inference)

;;; Fixtures

(defclass recording-resolver (entity-resolver)
  ((entities :initform (make-hash-table :test 'equal) :reader recorded-entities)
   (queries :initform '() :accessor recorded-queries)
   (index-count :initform 0 :accessor recorded-index-count)
   (noted :initform '() :accessor recorded-noted))
  (:documentation "Scores every defined entity whose normalized name shares the query's first three characters."))

(defmethod resolver-name ((resolver recording-resolver)) "lexical")

(defmethod index-cluster ((resolver recording-resolver) backend snapshot)
  (declare (ignore backend))
  (incf (recorded-index-count resolver))
  (drop-cluster-index resolver (snapshot-cluster-id snapshot))
  (dolist (entity (snapshot-entities snapshot))
    (setf (gethash (entity-qid entity) (recorded-entities resolver)) entity)))

(defmethod note-entities ((resolver recording-resolver) backend cluster-id entities)
  (declare (ignore backend cluster-id))
  (dolist (entity entities)
    (push (entity-qid entity) (recorded-noted resolver))
    (setf (gethash (entity-qid entity) (recorded-entities resolver)) entity)))

(defmethod drop-cluster-index ((resolver recording-resolver) cluster-id)
  (loop for qid in (alexandria:hash-table-keys (recorded-entities resolver))
        when (string= cluster-id (qid-cluster-id qid))
          do (remhash qid (recorded-entities resolver))))

(defmethod resolve-candidates ((resolver recording-resolver) cluster-id query &key aliases type-slug (limit 5))
  (declare (ignore aliases type-slug))
  (push query (recorded-queries resolver))
  (let* ((prefix (let ((term (normalize-term query))) (subseq term 0 (min 3 (length term)))))
         (hits (loop for entity being the hash-values of (recorded-entities resolver)
                     for name = (normalize-term (or (entity-canonical-name entity) (entity-slug entity)))
                     when (and (string= cluster-id (entity-cluster-id entity))
                               (not (entity-stub-p entity))
                               (plusp (length prefix))
                               (alexandria:starts-with-subseq prefix name))
                       collect (make-instance 'candidate :qid (entity-qid entity) :score 0.6 :match-kind :trigram
                                                         :matched-text (entity-canonical-name entity)))))
    (values (subseq (sort hits #'string< :key #'candidate-qid) 0 (min limit (length hits))) nil)))

(defclass stale-injecting-backend (cartulary.memory:memory-backend)
  ((failures :initform 0 :accessor injected-failures))
  (:documentation "Loses the next INJECTED-FAILURES compare-and-swaps, as if another writer won."))

(defmethod commit-changeset :around ((backend stale-injecting-backend) changeset)
  (if (plusp (injected-failures backend))
      (progn (decf (injected-failures backend))
             (error 'stale-cluster-version :expected (changeset-expected-version changeset)
                                           :actual (1+ (changeset-expected-version changeset))
                                           :message "Injected lost compare-and-swap."))
      (call-next-method)))

(defparameter *ic* "hc")

(defun ikb (&key (backend (cartulary.memory:make-memory-backend)) resolver)
  (backend-open backend)
  (engine:make-kb :backend backend :resolver resolver))

(defun ipredicate (slug cardinality value-kind)
  (list :slug slug :cardinality cardinality :value-kind value-kind))

(defun computing-kb (&rest arguments)
  "A general cluster with hardware > computer > minicomputer schema cards."
  (let ((kb (apply #'ikb arguments)))
    (engine:create-cluster kb :id *ic* :description "Historical computing" :layer-kind :general :agent-id "tester")
    (engine:define-type kb *ic* "hardware" :expected-predicates (list (ipredicate "made-by" :single :entity)))
    (engine:define-type kb *ic* "computer" :parent-type "hardware"
                        :expected-predicates (list (ipredicate "release-year" :single :literal)
                                                   (ipredicate "runs-os" :multi :entity)))
    (engine:define-type kb *ic* "minicomputer" :parent-type "computer"
                        :expected-predicates (list (ipredicate "word-size" :single :literal)))
    kb))

(defun iassert (subject predicate object)
  (list :subject subject :predicate predicate
        :object (if (stringp object) (list :entity object) (list :literal object))))

(defun itell (kb facts &rest arguments &key (agent-id "tester") (source-ref "test") &allow-other-keys)
  (apply #'tell kb *ic* facts :agent-id agent-id :source-ref source-ref
         (alexandria:remove-from-plist arguments :agent-id :source-ref)))

(defun iq (slug) (make-qid *ic* slug))

(defun ifact (kb fact-id)
  (engine::wm-fact (engine:state-wm (engine:ensure-cluster-state kb *ic*)) fact-id))

(defun istatus (kb fact-id) (fact-status (ifact kb fact-id)))

(defun result-schema-errors (tool result)
  (instance-errors (result->json result) (gw::tool-output-schema (gw::find-tool tool))))

(defmacro signals-condition ((condition &optional (var (gensym "CONDITION"))) &body body)
  "→ the condition of type CONDITION that BODY signalled, or NIL."
  `(handler-case (progn ,@body nil)
     (,condition (,var) ,var)))

(defun commit-derived (kb subject predicate object antecedents &key (rule "test-rule"))
  "Commit a :rule-justified fact directly to the backend, as a rule pack would. → its id."
  (let* ((state (engine:ensure-cluster-state kb *ic*))
         (changeset (make-changeset :cluster-id *ic* :expected-version (engine:state-version state)
                                    :agent-id "rules"))
         (fact (make-instance 'fact :id (make-uuid-v7) :cluster-id *ic* :subject (iq subject)
                                    :predicate predicate :object (make-entity-object (iq object)))))
    (changeset-insert changeset fact)
    (changeset-insert changeset (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id fact)
                                                              :support :rule :rule-name rule
                                                              :antecedents antecedents))
    (engine:commit-to-state kb state changeset)
    (fact-id fact)))

;;; Lifecycle helpers

(fiveam:test create-cluster-and-define-type
  (let* ((kb (computing-kb))
         (clusters (getf (engine:list-clusters kb) :clusters)))
    (fiveam:is (equal (list *ic*) (mapcar #'cluster-id clusters)))
    (fiveam:is (typep (engine:find-cluster kb *ic*) 'general-cluster))
    (fiveam:is (= 4 (cluster-version (engine:find-cluster kb *ic*))))
    (fiveam:is (null (result-schema-errors "list_clusters" (engine:list-clusters kb :layer-kind "general"))))
    (fiveam:is (null (getf (engine:list-clusters kb :layer-kind :synthesis) :clusters)))
    (let ((result (engine:define-type kb *ic* "minicomputer"
                                      :expected-predicates (list (ipredicate "bus" :multi :entity)))))
      (fiveam:is (equal '("bus" "made-by" "release-year" "runs-os" "word-size") (getf result :inherited-expected)))
      (fiveam:is (= 5 (getf result :cluster-version)))
      (fiveam:is (null (result-schema-errors "define_type" result))))
    (signals-validation ("expected_predicates")
      (engine:define-type kb *ic* "computer" :expected-predicates (list (ipredicate "release-year" :multi :literal))))
    (signals-validation ("id")
      (engine:create-cluster kb :id *ic* :description "again" :layer-kind :general))
    (let ((synth (getf (engine:create-cluster kb :id "synth/mux" :description "mux" :layer-kind "synthesis") :cluster)))
      (fiveam:is (string= "synth/mux@rev1" (cluster-id synth)))
      (fiveam:is (null (result-schema-errors "create_cluster" (list :cluster synth)))))
    (fiveam:is (typep (signals-condition (gate-not-ready)
                        (engine:create-cluster kb :id "app/mux" :description "app" :layer-kind :app-design
                                                  :imports '("synth/mux@rev1")))
                      'gate-not-ready))
    (fiveam:is (typep (signals-condition (cluster-not-found) (engine:find-cluster kb "nowhere")) 'cluster-not-found))))

;;; tell

(fiveam:test tell-returns-full-anti-neglect-envelope
  (let* ((resolver (make-instance 'recording-resolver))
         (kb (computing-kb :resolver resolver))
         (result (itell kb (list (iassert "pdp-11" "made-by" "dec")
                                 (iassert "pdp-11" "word-size" 16))
                        :entities (list (list :slug "pdp-11" :canonical-name "PDP-11" :type "minicomputer"
                                              :aliases '("PDP 11/20"))))))
    (fiveam:is (null (result-schema-errors "tell" result)) "~S" (result-schema-errors "tell" result))
    (fiveam:is (= 2 (length (getf result :fact-ids))))
    (fiveam:is (every #'uuid-v7-p (getf result :fact-ids)))
    (fiveam:is (equal (list (iq "dec") (iq "pdp-11")) (getf result :created-entities)))
    (fiveam:is (= 5 (getf result :cluster-version)))
    (fiveam:is (equal (list (iq "dec")) (getf result :frontier-stubs)))
    (let ((missing (first (getf result :missing-expected-facets))))
      (fiveam:is (string= (iq "pdp-11") (gethash "entity" missing)))
      (fiveam:is (string= "minicomputer" (gethash "type" missing)))
      (fiveam:is (equalp #("release-year" "runs-os") (gethash "predicates" missing))))
    (fiveam:is (null (getf result :active-contradictions)))
    (fiveam:is (null (getf result :possible-duplicates)))
    (let ((fact (ifact kb (first (getf result :fact-ids)))))
      (fiveam:is (eq :active (fact-status fact)))
      (fiveam:is (string= "tester" (fact-asserted-by fact)))
      (fiveam:is (string= "test" (fact-source-ref fact)))
      (fiveam:is (= 1 (fact-confidence fact))))
    (let ((pdp (engine::wm-entity (engine:state-wm (engine:ensure-cluster-state kb *ic*)) (iq "pdp-11"))))
      (fiveam:is (not (entity-stub-p pdp)))
      (fiveam:is (equal '("PDP 11/20") (entity-aliases pdp))))
    (fiveam:is (subsetp (list (iq "pdp-11") (iq "dec")) (recorded-noted resolver) :test #'string=)
               "tell :after notes created entities in the resolver")
    (let ((events (getf (engine:get-review-feed kb :cluster *ic*) :events)))
      (fiveam:is (equal '(:cluster-created :tell) (mapcar #'event-kind events)))
      (fiveam:is (null (result-schema-errors "get_review_feed" (engine:get-review-feed kb)))))
    (let ((again (itell kb (list (iassert "pdp-11" "made-by" "dec")))))
      (fiveam:is (equal (list (first (getf result :fact-ids))) (getf again :fact-ids))
                 "re-telling a live fact returns its id")
      (fiveam:is (null (getf again :created-entities))))))

(fiveam:test tell-accepts-wire-json-and-validates
  (let ((kb (computing-kb)))
    (let ((result (tell kb *ic* (coerce (gethash "facts" (j "{'facts':[{'subject':'pdp-8','predicate':'release-year','object':{'literal':1965,'datatype':'integer'}}]}"))
                                        'list)
                        :agent-id "wire" :source-ref "manual" :confidence 0.5
                        :entities (coerce (gethash "entities" (j "{'entities':[{'slug':'pdp-8','canonical_name':'PDP-8','type':'minicomputer'}]}"))
                                          'list))))
      (fiveam:is (null (result-schema-errors "tell" result)))
      (fiveam:is (= 0.5 (fact-confidence (ifact kb (first (getf result :fact-ids)))))))
    (signals-validation ("object") (itell kb (list (iassert "pdp-8" "made-by" 42))))
    (signals-validation ("object") (itell kb (list (iassert "pdp-8" "release-year" "y1965"))))
    (signals-validation ("source_ref") (itell kb (list (iassert "pdp-8" "note" 1)) :source-ref ""))
    (signals-validation ("facts") (itell kb '()))
    (signals-validation ("subject") (itell kb (list (iassert "Not A Slug" "note" 1))))
    (signals-validation ("source_anchor_keys")
      (itell kb (list (iassert "pdp-8" "note" 1)) :source-anchor-keys '("elisp:Nowhere")))
    (fiveam:is (= 5 (engine:state-version (engine:ensure-cluster-state kb *ic*))) "rejected tells commit nothing")))

(fiveam:test single-valued-conflicts-dispute-or-reject
  (let* ((kb (computing-kb))
         (first-id (first (getf (itell kb (list (iassert "pdp-11" "release-year" 1970))) :fact-ids)))
         (version (engine:state-version (engine:ensure-cluster-state kb *ic*))))
    (let ((conflict (signals-condition (single-valued-conflict)
                      (itell kb (list (iassert "pdp-11" "release-year" 1971)) :on-conflict :reject))))
      (fiveam:is (typep conflict 'single-valued-conflict))
      (fiveam:is (equal (list first-id) (single-valued-conflict-existing-fact-ids conflict)))
      (fiveam:is (string= "release-year" (single-valued-conflict-predicate conflict))))
    (fiveam:is (typep (signals-condition (single-valued-conflict)
                        (itell kb (list (iassert "vax" "release-year" 1977) (iassert "vax" "release-year" 1978))
                               :on-conflict "reject"))
                      'single-valued-conflict)
               "a batch cannot contradict itself under reject")
    (fiveam:is (= version (engine:state-version (engine:ensure-cluster-state kb *ic*))))
    (fiveam:is (eq :active (istatus kb first-id)))
    (let* ((result (itell kb (list (iassert "pdp-11" "release-year" 1971))))
           (second-id (first (getf result :fact-ids)))
           (contradictions (getf result :active-contradictions)))
      (fiveam:is (eq :disputed (istatus kb first-id)))
      (fiveam:is (eq :disputed (istatus kb second-id)))
      (fiveam:is (= 1 (length contradictions)))
      (fiveam:is (equalp (coerce (sort (list first-id second-id) #'string<) 'vector)
                         (gethash "fact_ids" (finding-detail (first contradictions)))))
      (fiveam:is (null (result-schema-errors "tell" result)))
      (fiveam:is (= 2 (getf (ask kb *ic* (list :subject "pdp-11" :predicate "release-year")) :total)))
      (let ((untold (untell kb *ic* second-id :reason "1971 was the PDP-11/45" :agent-id "tester")))
        (fiveam:is (string= second-id (getf untold :retracted)))
        (fiveam:is (null (getf untold :cascaded)))
        (fiveam:is (null (result-schema-errors "untell" untold))))
      (fiveam:is (eq :retracted (istatus kb second-id)))
      (fiveam:is (eq :active (istatus kb first-id)) "the surviving value is no longer disputed")
      (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("single-valued-contradiction")) :findings))))
    (let* ((batch (itell kb (list (iassert "vax" "release-year" 1977) (iassert "vax" "release-year" 1978))))
           (ids (getf batch :fact-ids)))
      (fiveam:is (equal '(:disputed :disputed) (mapcar (lambda (id) (istatus kb id)) ids)))
      (fiveam:is (= 1 (length (getf batch :active-contradictions)))))))

(fiveam:test tell-auto-creates-frontier-stubs
  (let* ((kb (computing-kb))
         (told (itell kb (list (iassert "pdp-11" "uses-bus" "unibus")
                               (iassert "pdp-11" "about" "books#soul-of-a-new-machine"))))
         (frontier (get-frontier kb *ic*)))
    (fiveam:is (equal (list (iq "pdp-11") (iq "unibus")) (getf told :created-entities))
               "undefined own-cluster subjects and objects become stubs; foreign QIDs do not")
    (fiveam:is (equal (list (iq "pdp-11") (iq "unibus")) (getf told :frontier-stubs)))
    (fiveam:is (null (result-schema-errors "get_frontier" frontier)))
    (fiveam:is (= 2 (getf frontier :total)))
    (let ((unibus (find (iq "unibus") (getf frontier :stubs) :key (lambda (stub) (gethash "qid" stub)) :test #'string=)))
      (fiveam:is (equalp (vector (first (getf told :fact-ids))) (gethash "referenced_by" unibus)))
      (fiveam:is (not (nth-value 1 (gethash "inferred_meta_kind" unibus)))))
    (fiveam:is (entity-stub-p (engine::wm-entity (engine:state-wm (engine:ensure-cluster-state kb *ic*)) (iq "unibus"))))
    (let ((defined (itell kb (list (iassert "unibus" "width" 18))
                          :entities (list (list :slug "unibus" :canonical-name "Unibus")))))
      (fiveam:is (null (getf defined :created-entities)) "defining a stub creates nothing new")
      (fiveam:is (null (getf defined :frontier-stubs))))
    (fiveam:is (equal (list (iq "pdp-11")) (mapcar (lambda (stub) (gethash "qid" stub))
                                                    (getf (get-frontier kb *ic*) :stubs))))
    (fiveam:is (not (entity-stub-p (engine::wm-entity (engine:state-wm (engine:ensure-cluster-state kb *ic*))
                                                      (iq "unibus")))))))

;;; untell, explain

(fiveam:test untell-cascades-through-the-jtms
  (let* ((kb (computing-kb))
         (premise (first (getf (itell kb (list (iassert "pdp-11" "made-by" "dec"))) :fact-ids)))
         (other (first (getf (itell kb (list (iassert "vax" "made-by" "dec"))) :fact-ids)))
         (derived (commit-derived kb "dec" "makes" "pdp-11" (list premise)))
         (chained (commit-derived kb "dec" "competes-with" "dg" (list derived)))
         (joint (commit-derived kb "dec" "is-a" "vendor" (list premise other))))
    (fiveam:is (equal '(:active :active :active) (mapcar (lambda (id) (istatus kb id)) (list derived chained joint))))
    (let ((tree (getf (explain kb *ic* chained) :tree)))
      (fiveam:is (string= "rule" (gethash "support" tree)))
      (fiveam:is (string= "test-rule" (gethash "rule" tree)))
      (let ((derived-node (aref (gethash "antecedents" tree) 0)))
        (fiveam:is (string= premise (gethash "fact_id" (aref (gethash "antecedents" derived-node) 0)))))
      (fiveam:is (null (result-schema-errors "explain" (explain kb *ic* chained)))))
    (fiveam:is (= 3 (getf (ask kb *ic* (list :subject "dec")) :total)))
    (fiveam:is (zerop (getf (ask kb *ic* (list :subject "dec") :include-inferred nil) :total))
               "include_inferred false hides rule conclusions")
    (let ((result (untell kb *ic* premise :reason "wrong maker" :agent-id "tester")))
      (fiveam:is (equal (sort (list derived chained joint) #'string<) (getf result :cascaded)))
      (fiveam:is (null (result-schema-errors "untell" result))))
    (dolist (id (list premise derived chained joint))
      (fiveam:is (eq :retracted (istatus kb id)))
      (fiveam:is (string= premise (fact-retraction-cause (ifact kb id))) "every cascaded fact names its root"))
    (fiveam:is (eq :active (istatus kb other)))
    (fiveam:is (string= "retracted" (gethash "status" (getf (explain kb *ic* derived) :tree))))
    (fiveam:is (zerop (getf (ask kb *ic* (list :subject "dec")) :total)))
    (fiveam:is (= 3 (getf (ask kb *ic* (list :subject "dec") :include-retracted t) :total)))
    (let ((retold (first (getf (itell kb (list (iassert "pdp-11" "made-by" "dec"))) :fact-ids))))
      (fiveam:is (string/= premise retold) "a re-told premise is a new fact")
      (fiveam:is (eq :retracted (istatus kb derived)) "and does not resurrect old conclusions"))
    (signals-validation ("fact_id") (untell kb *ic* premise :reason "again"))
    (signals-validation ("reason") (untell kb *ic* other :reason ""))
    (fiveam:is (typep (signals-condition (fact-not-found) (untell kb *ic* (make-uuid-v7) :reason "missing"))
                      'fact-not-found))
    (fiveam:is (typep (signals-condition (fact-not-found) (explain kb *ic* (make-uuid-v7))) 'fact-not-found))
    (fiveam:is (equal '(:cluster-created :tell :tell :untell :tell)
                      (mapcar #'event-kind (getf (engine:get-review-feed kb :cluster *ic*) :events))))))

;;; ask, list-all

(defun populate-hardware (kb)
  (itell kb (list (iassert "pdp-11" "made-by" "dec") (iassert "pdp-11" "word-size" 16)
                  (iassert "vax" "made-by" "dec") (iassert "vax" "release-year" 1977)
                  (iassert "vax" "runs-os" "vms") (iassert "dec" "founded" 1957)
                  (iassert "rl02" "made-by" "dec"))
         :entities (list (list :slug "pdp-11" :canonical-name "PDP-11" :type "minicomputer")
                         (list :slug "vax" :canonical-name "VAX" :type "computer")
                         (list :slug "rl02" :canonical-name "RL02" :type "hardware")
                         (list :slug "dec" :canonical-name "Digital Equipment Corporation" :type "company"))))

(fiveam:test ask-and-list-all-follow-schema-card-subtypes
  (let ((kb (computing-kb)))
    (populate-hardware kb)
    (flet ((subjects (result) (remove-duplicates (mapcar #'fact-subject (getf result :facts)) :test #'string=)))
      (let ((made-by-computers (ask kb *ic* (list :subject-type "computer" :predicate "made-by"))))
        (fiveam:is (equal (list (iq "pdp-11") (iq "vax")) (subjects made-by-computers)))
        (fiveam:is (null (result-schema-errors "ask" made-by-computers))))
      (fiveam:is (equal (list (iq "vax"))
                        (subjects (ask kb *ic* (list :subject-type "computer") :include-subtypes nil))))
      (fiveam:is (equal (list (iq "pdp-11") (iq "rl02") (iq "vax"))
                        (subjects (ask kb *ic* (list :subject-type "hardware")))))
      (fiveam:is (= 3 (getf (ask kb *ic* (list :object (list :entity "dec"))) :total)))
      (fiveam:is (= 1 (getf (ask kb *ic* (j "{'subject':'vax','object':{'literal':1977}}")) :total)))
      (fiveam:is (zerop (getf (ask kb *ic* (list :subject-type "nothing")) :total))))
    (let ((computers (list-all kb *ic* "computer")))
      (fiveam:is (null (result-schema-errors "list_all" computers)))
      (fiveam:is (equal (list (iq "pdp-11") (iq "vax")) (mapcar (lambda (e) (gethash "qid" e)) (getf computers :entities))))
      (fiveam:is (equalp #("release-year" "runs-os")
                         (gethash "missing_facets" (first (getf computers :entities))))))
    (fiveam:is (= 3 (getf (list-all kb *ic* "hardware") :total)))
    (fiveam:is (= 1 (getf (list-all kb *ic* "hardware" :include-subtypes nil) :total)))
    (let ((incomplete (list-all kb *ic* "computer" :only-incomplete t)))
      (fiveam:is (equal (list (iq "pdp-11")) (mapcar (lambda (e) (gethash "qid" e)) (getf incomplete :entities)))))))

(fiveam:test ask-is-exhaustive-without-truncation
  (let ((kb (computing-kb)))
    (dotimes (batch 5)
      (itell kb (loop for i from (* batch 200) below (* (1+ batch) 200)
                      collect (iassert "catalog" "lists" (format nil "item-~4,'0D" i)))))
    (let ((all (ask kb *ic* (list :subject "catalog" :predicate "lists"))))
      (fiveam:is (= 1000 (getf all :total)))
      (fiveam:is (= 1000 (length (getf all :facts))))
      (fiveam:is (equal (sort (mapcar #'fact-id (getf all :facts)) #'string<) (mapcar #'fact-id (getf all :facts))))
      (fiveam:is (null (result-schema-errors "ask" all))))
    (fiveam:is (= 1000 (length (getf (ask kb *ic* (list :predicate "lists")) :facts))))
    (fiveam:is (= 1000 (length (getf (ask kb *ic* '()) :facts))))
    (let ((limited (ask kb *ic* (list :predicate "lists") :limit 10)))
      (fiveam:is (= 10 (length (getf limited :facts))))
      (fiveam:is (= 1000 (getf limited :total))))
    (fiveam:is (= 1001 (getf (get-frontier kb *ic*) :total)))))

;;; get-gaps

(fiveam:test get-gaps-filters-by-target-and-kind
  (let ((kb (computing-kb)))
    (populate-hardware kb)
    (itell kb (list (iassert "vax" "release-year" 1978)))
    (let ((all (get-gaps kb *ic*)))
      (fiveam:is (null (result-schema-errors "get_gaps" all)))
      (fiveam:is (= 1 (gethash "single-valued-contradiction" (getf all :counts))))
      (fiveam:is (= 1 (gethash "missing-expected-facet" (getf all :counts))))
      (fiveam:is (= 1 (gethash "frontier-stub" (getf all :counts)))))
    (fiveam:is (equal '(:single-valued-contradiction)
                      (mapcar #'finding-kind (getf (get-gaps kb *ic* :target "vax") :findings))))
    (fiveam:is (equal '(:missing-expected-facet)
                      (mapcar #'finding-kind (getf (get-gaps kb *ic* :target (iq "pdp-11")
                                                                     :kinds #("missing-expected-facet"))
                                                   :findings))))
    (fiveam:is (= 2 (length (getf (get-gaps kb *ic* :target "computer") :findings))))
    (signals-validation ("kinds") (get-gaps kb *ic* :kinds '("not-a-kind")))))

(defun quality-kb ()
  (let ((kb (ikb)))
    (engine:create-cluster kb :id *ic* :description "Multiplexer ontology" :layer-kind :general :agent-id "tester")
    (engine:define-type kb *ic* "thing" :meta-kind "concept")
    (itell kb (list (iassert "pane" "belongs-to" "frame")
                    (iassert "frame" "changed-incarnation-clears-short-id-table" 1)
                    (iassert "orphan" "note" 1)
                    (iassert "dec" "founded" 1957))
           :entities (list (list :slug "frame" :type "thing" :summary "Top-level frame.")
                           (list :slug "pane" :type "thing" :summary "   ")
                           (list :slug "orphan" :type "thing" :summary "Nothing points here.")
                           (list :slug "dec")))
    kb))

(defun quality-subjects (kb kind)
  (mapcar (lambda (finding) (first (finding-subjects finding)))
          (getf (get-gaps kb *ic* :kinds (list kind)) :findings)))

(fiveam:test ontology-quality-lints-are-advisory
  (let ((kb (quality-kb)))
    (fiveam:is (equal (list (iq "pane")) (quality-subjects kb "missing-summary"))
               "blank summaries count as missing; :general entities are exempt")
    (fiveam:is (equal (list (iq "frame")) (quality-subjects kb "overly-specific-predicate")))
    (fiveam:is (equal "changed-incarnation-clears-short-id-table"
                      (gethash "predicate" (finding-detail (first (getf (get-gaps kb *ic* :kinds '("overly-specific-predicate"))
                                                                       :findings))))))
    (fiveam:is (equal (list (iq "orphan")) (quality-subjects kb "isolated-entity")))
    (fiveam:is (null (quality-subjects kb "flat-taxonomy")))
    (let ((all (get-gaps kb *ic*)))
      (fiveam:is (null (result-schema-errors "get_gaps" all)))
      (fiveam:is (every (lambda (finding) (eq :advisory (finding-severity finding))) (getf all :findings))))
    (itell kb (list (iassert "frame" "changed-incarnation-clears-short-id-table" 2)))
    (fiveam:is (null (quality-subjects kb "overly-specific-predicate")) "a predicate used twice is vocabulary")))

(fiveam:test flat-taxonomy-needs-many-concepts-and-no-subsumption
  (let ((kb (quality-kb)))
    (itell kb (loop for i below 12 collect (iassert (format nil "c~D" i) "belongs-to" "frame"))
           :entities (loop for i below 12 collect (list :slug (format nil "c~D" i) :type "thing" :summary "c")))
    (fiveam:is (equal '(nil) (mapcar #'finding-subjects
                                     (getf (get-gaps kb *ic* :kinds '("flat-taxonomy")) :findings))))
    (fiveam:is (= 15 (gethash "concepts" (finding-detail (first (getf (get-gaps kb *ic* :kinds '("flat-taxonomy"))
                                                                     :findings))))))
    (itell kb (list (iassert "c1" "supertype" "c0")))
    (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("flat-taxonomy")) :findings)))))

;;; resolve-entity and duplicates

(fiveam:test exact-normalized-match-precedes-resolver
  (let* ((resolver (make-instance 'recording-resolver))
         (kb (computing-kb :resolver resolver)))
    (populate-hardware kb)
    (itell kb (list (iassert "pdp-10" "word-size" 36))
           :entities (list (list :slug "pdp-10" :canonical-name "PDP-10" :type "computer")))
    (let ((result (engine:resolve-entity kb *ic* "pdp 11")))
      (fiveam:is (string= (iq "pdp-11") (getf result :exact)))
      (fiveam:is (equal (list (iq "pdp-10")) (mapcar #'candidate-qid (getf result :candidates)))
                 "fuzzy candidates exclude the exact match")
      (fiveam:is (string= "lexical" (getf result :resolver)))
      (fiveam:is (eq :false (getf result :degraded)))
      (fiveam:is (null (result-schema-errors "resolve_entity" result))))
    (fiveam:is (string= (iq "dec") (getf (engine:resolve-entity kb *ic* "DIGITAL equipment corporation") :exact)))
    (fiveam:is (eq :null (getf (engine:resolve-entity kb *ic* "Data General") :exact)))
    (let ((duplicate (signals-condition (duplicate-entity)
                       (itell kb (list (iassert "pdp11" "word-size" 16))
                              :entities (list (list :slug "pdp11" :canonical-name "PDP 11"))))))
      (fiveam:is (typep duplicate 'duplicate-entity))
      (fiveam:is (string= (iq "pdp-11") (duplicate-entity-existing-qid duplicate))))
    (let ((forced (itell kb (list (iassert "pdp11" "word-size" 16))
                         :entities (list (list :slug "pdp11" :canonical-name "PDP 11" :force-new t)))))
      (fiveam:is (equal (list (iq "pdp11")) (getf forced :created-entities)))
      (let ((entry (first (getf forced :possible-duplicates))))
        (fiveam:is (string= "PDP 11" (gethash "query" entry)))
        (fiveam:is (equal (list (iq "pdp-10") (iq "pdp-11"))
                          (map 'list (lambda (candidate) (gethash "qid" candidate)) (gethash "candidates" entry)))))
      (fiveam:is (null (result-schema-errors "tell" forced))))
    (let* ((no-resolver (computing-kb)))
      (populate-hardware no-resolver)
      (let ((result (engine:resolve-entity no-resolver *ic* "pdp 11")))
        (fiveam:is (string= (iq "pdp-11") (getf result :exact)) "exact matches need no resolver")
        (fiveam:is (eq t (getf result :degraded)))))))

;;; Concurrency and compare-and-swap

(fiveam:test cas-retry-under-contention
  (let* ((backend (cartulary.memory:make-memory-backend))
         (writer (computing-kb :backend backend))
         (other (ikb :backend backend)))
    (engine:ensure-cluster-state other *ic*)
    (itell writer (list (iassert "pdp-11" "word-size" 16)))
    (let ((result (tell other *ic* (list (iassert "vax" "word-size" 32)) :agent-id "other" :source-ref "test")))
      (fiveam:is (= 6 (getf result :cluster-version)))
      (fiveam:is (= 1 (engine:kb-retry-count other)) "a stale cached state is reloaded once"))
    (fiveam:is (= 2 (getf (ask other *ic* (list :predicate "word-size")) :total)))
    (let ((threads (loop for thread below 8
                         collect (let ((thread thread))
                                   (bt:make-thread
                                    (lambda ()
                                      (dotimes (i 5)
                                        (itell writer (list (iassert (format nil "t~D-~D" thread i) "word-size" 8))))))))))
      (mapc #'bt:join-thread threads))
    (fiveam:is (= 46 (engine:state-version (engine:ensure-cluster-state writer *ic*))))
    (fiveam:is (= 1 (engine:kb-retry-count writer))
               "one KB serializes its own writers; only its first write found the cache stale")
    (fiveam:is (= 42 (getf (ask writer *ic* (list :predicate "word-size")) :total))))
  (let* ((backend (make-instance 'stale-injecting-backend))
         (kb (computing-kb :backend backend)))
    (setf (injected-failures backend) 3)
    (fiveam:is (= 5 (getf (itell kb (list (iassert "pdp-11" "word-size" 16))) :cluster-version)))
    (fiveam:is (= 3 (engine:kb-retry-count kb)))
    (fiveam:is (= 10 (engine:kb-max-retries kb)) "the default tolerates ten lost swaps")
    (setf (injected-failures backend) 10)
    (fiveam:is (= 6 (getf (itell kb (list (iassert "vax" "word-size" 32))) :cluster-version)))
    (fiveam:is (= 13 (engine:kb-retry-count kb)))
    (setf (injected-failures backend) 11)
    (fiveam:is (typep (signals-condition (stale-cluster-version) (itell kb (list (iassert "vt100" "word-size" 8))))
                      'stale-cluster-version)
               "the eleventh lost swap surfaces")
    (setf (injected-failures backend) 0)
    (fiveam:is (= 2 (getf (ask kb *ic* (list :predicate "word-size")) :total)))
    (fiveam:is (= 7 (getf (itell kb (list (iassert "vt100" "word-size" 8))) :cluster-version)))))

;;; Guards

(defun design-kb (&key (gate :draft))
  "synth/mux@rev1 with one component, and app/mux importing it."
  (let ((kb (ikb)))
    (engine:create-cluster kb :id "synth/mux" :description "mux" :layer-kind :synthesis)
    (let ((engine:*derivation-context* '(:operator :borrow)))
      (tell kb "synth/mux@rev1" (list (list :subject "pane" :predicate "summary" :object (list :literal "a pane")))
            :entities (list (list :slug "pane" :canonical-name "Pane")) :source-ref "derivation" :agent-id "synth"))
    (unless (eq gate :draft)
      (let* ((state (engine:ensure-cluster-state kb "synth/mux@rev1"))
             (changeset (make-changeset :cluster-id "synth/mux@rev1" :expected-version (engine:state-version state))))
        (changeset-update changeset :cluster-gate :cluster-id "synth/mux@rev1" :gate-status gate)
        (engine:commit-to-state kb state changeset)))
    (engine:create-cluster kb :id "app/mux" :description "app" :layer-kind :app-design
                              :imports '("synth/mux@rev1") :allow-draft-imports t)
    (engine:define-type kb "app/mux" "concept-card" :meta-kind :concept
                        :expected-predicates (list (ipredicate "notes" :multi :literal)))
    kb))

(defun design-tell (kb facts &rest entities)
  (tell kb "app/mux" facts :entities entities :agent-id "designer" :source-ref "design"))

(fiveam:test cluster-guards
  (let ((kb (design-kb)))
    (engine:create-cluster kb :id "synth/mux@rev2" :description "reweighted" :layer-kind :synthesis)
    (dolist (attempt (list (lambda () (engine:define-type kb "synth/mux@rev1" "thing"
                                                          :expected-predicates (list (ipredicate "x" :multi :literal))))
                           (lambda () (let ((engine:*derivation-context* '(:operator :borrow)))
                                        (tell kb "synth/mux@rev1" (list (iassert "pane" "note" 1)) :source-ref "late")))
                           (lambda () (untell kb "synth/mux@rev1" (make-uuid-v7) :reason "late"))))
      (let ((condition (signals-condition (revision-immutable) (funcall attempt))))
        (fiveam:is (typep condition 'revision-immutable))
        (fiveam:is (equal "synth/mux@rev2" (and condition (revision-immutable-superseded-by condition))))))
    (fiveam:is (= 1 (length (getf (let ((engine:*derivation-context* '(:operator :borrow)))
                                    (tell kb "synth/mux@rev2" (list (iassert "pane" "note" 1)) :source-ref "ok"))
                                  :fact-ids))))))

(fiveam:test app-design-guards-require-traceability
  (let ((kb (design-kb)))
    (flet ((violation (condition &rest arguments)
             (let ((signalled (signals-condition (layer-boundary-violation) (apply #'design-tell kb arguments))))
               (fiveam:is (typep signalled condition) "~S signalled ~S" condition signalled)
               signalled)))
      (let ((untraceable (violation 'untraceable-design-entity
                                    (list (list :subject "pane-view" :predicate "renders"
                                                :object (list :entity "synth/mux@rev1#pane")))
                                    (list :slug "pane-view" :canonical-name "Pane view"))))
        (fiveam:is (string= "app/mux#pane-view" (layer-boundary-violation-offending untraceable)))
        (fiveam:is (string= "untraceable-design-entity" (layer-boundary-violation-rule untraceable))))
      (violation 'untraceable-design-entity
                 (list (list :subject "card" :predicate "realizes" :object (list :entity "synth/mux@rev1#pane")))
                 (list :slug "card" :canonical-name "Card" :type "concept-card"))
      (violation 'untraceable-design-entity
                 (list (list :subject "pane-view" :predicate "realizes" :object (list :entity "split-view"))))
      (violation 'cross-layer-reference
                 (list (list :subject "pane-view" :predicate "realizes" :object (list :entity "synth/other@rev1#pane"))))
      (violation 'phantom-import
                 (list (list :subject "pane-view" :predicate "realizes" :object (list :entity "synth/mux@rev1#window")))))
    (let* ((result (design-tell kb (list (list :subject "pane-view" :predicate "realizes"
                                               :object (list :entity "synth/mux@rev1#pane"))
                                         (list :subject "pane-view" :predicate "notes" :object (list :literal "spare")))
                                (list :slug "pane-view" :canonical-name "Pane view"))))
      (fiveam:is (equal '("app/mux#pane-view") (getf result :created-entities)))
      (fiveam:is (eq :blocked (fact-status (engine::wm-fact (engine:state-wm (engine:ensure-cluster-state kb "app/mux"))
                                                           (first (getf result :fact-ids)))))
                 "facts stay blocked while the imported synthesis gate is not ready")
      (fiveam:is (string= "gate:synth/mux@rev1"
                          (gethash "fact_id" (aref (gethash "antecedents" (getf (explain kb "app/mux" (first (getf result :fact-ids)))
                                                                               :tree))
                                                   0)))))
    (let* ((ready (design-kb :gate :ready))
           (result (tell ready "app/mux" (list (list :subject "pane-view" :predicate "tests-invariant"
                                                     :object (list :entity "synth/mux@rev1#pane")))
                         :entities (list (list :slug "pane-view" :canonical-name "Pane view"))
                         :agent-id "designer" :source-ref "design")))
      (fiveam:is (eq :active (fact-status (engine::wm-fact (engine:state-wm (engine:ensure-cluster-state ready "app/mux"))
                                                          (first (getf result :fact-ids)))))))))

(fiveam:test explicit-absence-tell-ask-contradiction-and-untell
  (let ((kb (computing-kb)))
    (engine:define-type kb *ic* "computer"
                        :expected-predicates (list (ipredicate "resistant-to" :multi :entity)))
    ;; Telling {"absent": true} on an entity-valued predicate succeeds, satisfies missing-expected-facets,
    ;; and spawns no frontier stub.
    (let* ((told (itell kb (list (j "{'subject':'pdp-11','predicate':'made-by','object':{'entity':'dec'}}")
                                 (j "{'subject':'pdp-11','predicate':'release-year','object':{'literal':1970}}")
                                 (j "{'subject':'pdp-11','predicate':'runs-os','object':{'absent':true}}")
                                 (j "{'subject':'pdp-11','predicate':'resistant-to','object':{'absent':true}}")
                                 (j "{'subject':'pdp-11','predicate':'word-size','object':{'literal':16}}"))
                        :entities (list (list :slug "pdp-11" :canonical-name "PDP-11" :type "minicomputer")
                                        (list :slug "dec" :canonical-name "DEC"))))
           (absent-os-id (third (getf told :fact-ids)))
           (absent-res-id (fourth (getf told :fact-ids))))
      (fiveam:is (null (result-schema-errors "tell" told)) "~S" (result-schema-errors "tell" told))
      (fiveam:is (null (getf told :missing-expected-facets)))
      (fiveam:is (null (getf told :frontier-stubs)))
      (fiveam:is (null (getf told :active-contradictions)))
      (fiveam:is (absent-object-p (fact-object (ifact kb absent-res-id))))
      (fiveam:is (zerop (getf (list-all kb *ic* "minicomputer" :only-incomplete t) :total)))
      ;; Re-telling the same (:absent) fact deduplicates and returns the same fact ID.
      (let ((dup (itell kb (list (list :subject "pdp-11" :predicate "resistant-to" :object (make-absent-object))))))
        (fiveam:is (equal (list absent-res-id) (getf dup :fact-ids))))
      ;; ask() with {"absent": true} matches only absent facts; omitting object returns positive + absent.
      (let ((only-absent (ask kb *ic* (j "{'subject':'pdp-11','object':{'absent':true}}")))
            (all-pdp (ask kb *ic* (list :subject "pdp-11"))))
        (fiveam:is (null (result-schema-errors "ask" only-absent)))
        (fiveam:is (= 2 (getf only-absent :total)))
        (fiveam:is (every (lambda (f) (absent-object-p (fact-object f))) (getf only-absent :facts)))
        (fiveam:is (= 5 (getf all-pdp :total))))
      ;; Reject malformed absent refs.
      (signals-validation ("object")
        (itell kb (list (j "{'subject':'pdp-11','predicate':'runs-os','object':{'absent':false}}"))))
      (signals-validation ("object")
        (itell kb (list (j "{'subject':'pdp-11','predicate':'runs-os','object':{'absent':true,'entity':'dec'}}"))))
      ;; Asserting a positive fact on the same predicate as (:absent) emits :blocking :absence-contradiction.
      (let* ((conflict (itell kb (list (iassert "pdp-11" "resistant-to" "heat"))
                              :entities (list (list :slug "heat" :canonical-name "Heat"))))
             (pos-res-id (first (getf conflict :fact-ids)))
             (contradictions (getf conflict :active-contradictions)))
        (fiveam:is (null (result-schema-errors "tell" conflict)))
        (fiveam:is (= 1 (length contradictions)))
        (fiveam:is (eq :absence-contradiction (finding-kind (first contradictions))))
        (fiveam:is (eq :blocking (finding-severity (first contradictions))))
        (fiveam:is (= 1 (gethash "absence-contradiction" (getf (get-gaps kb *ic*) :counts))))
        ;; Retracting the absent fact resolves :absence-contradiction cleanly.
        (untell kb *ic* absent-res-id :reason "actually resistant to heat" :agent-id "tester")
        (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("absence-contradiction")) :findings)))
        (fiveam:is (eq :active (istatus kb pos-res-id))))
      ;; Single-valued predicate with absent + positive: emits :absence-contradiction without :single-valued-contradiction,
      ;; and untelling resolves dispute and contradiction.
      (let* ((sv-conflict (itell kb (list (j "{'subject':'pdp-11','predicate':'made-by','object':{'absent':true}}"))))
             (sv-abs-id (first (getf sv-conflict :fact-ids))))
        (fiveam:is (= 1 (length (getf sv-conflict :active-contradictions))))
        (fiveam:is (eq :absence-contradiction (finding-kind (first (getf sv-conflict :active-contradictions)))))
        (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("single-valued-contradiction")) :findings)))
        (untell kb *ic* sv-abs-id :reason "DEC definitely made it" :agent-id "tester")
        (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("absence-contradiction")) :findings)))
        (fiveam:is (eq :active (istatus kb (first (getf told :fact-ids)))))
        (fiveam:is (eq :active (istatus kb absent-os-id)))))))

(fiveam:test opt-in-source-anchors-on-general-and-app-design-clusters
  (let ((kb (computing-kb)))
    ;; With 0 anchors registered, a general cluster has 0 :uncataloged-anchor findings.
    (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("uncataloged-anchor")) :findings)))
    ;; Seeding anchors on a general cluster succeeds and emits :advisory :uncataloged-anchor findings.
    (let ((seeded (engine:seed-source-anchors
                   kb *ic* (list (list :anchor-key "sym:pdp-11" :kind :package-symbol :locator "hw.lisp:1")
                                 (list :anchor-key "sym:vax" :kind :package-symbol :locator "hw.lisp:2"))
                   :agent-id "seeder")))
      (fiveam:is (equal '(:inserted 2 :already-present 0 :total-uncataloged 2) seeded)))
    (let ((gaps (getf (get-gaps kb *ic* :kinds '("uncataloged-anchor")) :findings)))
      (fiveam:is (= 2 (length gaps)))
      (fiveam:is (every (lambda (f) (eq :advisory (finding-severity f))) gaps)))
    ;; tell without source_anchor_keys remains valid (optional on general).
    (itell kb (list (iassert "dec" "founded" 1957))
           :entities (list (list :slug "dec" :canonical-name "DEC")))
    ;; tell with unknown source_anchor_keys is rejected.
    (signals-validation ("source_anchor_keys")
      (itell kb (list (iassert "pdp-11" "word-size" 16)) :source-anchor-keys '("sym:missing")))
    ;; tell with valid source_anchor_keys attaches anchor_ids and transitions anchor to :cataloged.
    (let* ((told (itell kb (list (iassert "pdp-11" "word-size" 16))
                        :entities (list (list :slug "pdp-11" :canonical-name "PDP-11" :type "minicomputer"))
                        :source-anchor-keys '("sym:pdp-11")))
           (fact (ifact kb (first (getf told :fact-ids))))
           (anchor (engine::wm-anchor (engine:state-wm (engine:ensure-cluster-state kb *ic*)) "sym:pdp-11")))
      (fiveam:is (equal (list (source-anchor-id anchor)) (fact-anchor-ids fact)))
      (fiveam:is (eq :cataloged (source-anchor-coverage-status anchor))))
    (fiveam:is (= 1 (length (getf (get-gaps kb *ic* :kinds '("uncataloged-anchor")) :findings))))
    ;; mark_anchor_out_of_scope works on general clusters and clears the remaining finding.
    (let ((scoped (engine:mark-anchor-out-of-scope
                   kb *ic* '("sym:vax")
                   "VAX belongs to the 32-bit era cluster rather than this manifest."
                   :agent-id "reviewer")))
      (fiveam:is (equal '(:updated 1 :remaining-uncataloged 0) scoped)))
    (fiveam:is (null (getf (get-gaps kb *ic* :kinds '("uncataloged-anchor")) :findings))))
  ;; App-design clusters also support opt-in anchors; synthesis clusters reject them.
  (let ((dkb (design-kb :gate :ready)))
    (fiveam:is (equal '(:inserted 1 :already-present 0 :total-uncataloged 1)
                      (engine:seed-source-anchors
                       dkb "app/mux" (list (list :anchor-key "ui:pane-view" :kind :source-file :locator "pane.lisp"))
                       :agent-id "seeder")))
    (let ((gaps (getf (get-gaps dkb "app/mux" :kinds '("uncataloged-anchor")) :findings)))
      (fiveam:is (= 1 (length gaps)))
      (fiveam:is (eq :advisory (finding-severity (first gaps)))))
    (tell dkb "app/mux" (list (list :subject "pane-view" :predicate "realizes"
                                    :object (list :entity "synth/mux@rev1#pane")))
          :entities (list (list :slug "pane-view" :canonical-name "Pane view"))
          :source-anchor-keys '("ui:pane-view") :source-ref "pane.lisp" :agent-id "designer")
    (fiveam:is (null (getf (get-gaps dkb "app/mux" :kinds '("uncataloged-anchor")) :findings)))
    (signals-validation ("cluster")
      (engine:seed-source-anchors
       dkb "synth/mux@rev1" (list (list :anchor-key "s:1" :kind :source-file :locator "s.lisp"))))))

(fiveam:test bidirectional-inverse-predicate-inference-in-ask
  (let ((kb (ikb)))
    (engine:create-cluster kb :id *ic* :description "Inverse inference test" :layer-kind :general :agent-id "tester")
    ;; Declare eaten-by -> eats-material on one side only, plus subtype hierarchy and symmetric/multi-inverse predicates.
    (engine:define-type kb *ic* "entity-base"
                        :expected-predicates (list (list :slug "eaten-by" :cardinality :multi
                                                         :value-kind :entity :inverse "eats-material")
                                                   (list :slug "allied-with" :cardinality :multi
                                                         :value-kind :entity :inverse "allied-with")
                                                   (list :slug "forged-by" :cardinality :multi
                                                         :value-kind :entity :inverse "crafted")
                                                   (list :slug "carved-by" :cardinality :multi
                                                         :value-kind :entity :inverse "crafted")
                                                   (list :slug "tag-of" :cardinality :multi
                                                         :value-kind :entity :inverse "tagged-as")))
    ;; Declaring an inverse on a literal-valued predicate is rejected.
    (signals-validation ("inverse")
      (engine:define-type kb *ic* "entity-base"
                          :expected-predicates (list (list :slug "bad-lit" :cardinality :multi
                                                           :value-kind :literal :inverse "bad-inv"))))
    (engine:define-type kb *ic* "creature" :parent-type "entity-base"
                        :expected-predicates (list (ipredicate "hp" :single :literal)))
    (engine:define-type kb *ic* "monster" :parent-type "creature"
                        :expected-predicates (list (ipredicate "cr" :single :literal)))
    (engine:define-type kb *ic* "material" :parent-type "entity-base"
                        :expected-predicates (list (ipredicate "hardness" :single :literal)))
    ;; Forward assertion: (iron, eaten-by, rust-monster)
    (let* ((told (itell kb (list (iassert "iron" "eaten-by" "rust-monster"))
                        :source-ref "bestiary:42" :confidence 0.85d0
                        :entities (list (list :slug "iron" :canonical-name "Iron" :type "material")
                                        (list :slug "rust-monster" :canonical-name "Rust Monster" :type "monster"))))
           (src-id (first (getf told :fact-ids))))
      ;; Querying ask(subject: rust-monster, predicate: eats-material) returns inferred (rust-monster, eats-material, iron).
      (let* ((res1 (ask kb *ic* (list :subject "rust-monster" :predicate "eats-material")))
             (res2 (ask kb *ic* (list :subject "rust-monster" :predicate "eats-material")))
             (inv (first (getf res1 :facts))))
        (fiveam:is (null (result-schema-errors "ask" res1)) "~S" (result-schema-errors "ask" res1))
        (fiveam:is (= 1 (getf res1 :total)))
        (fiveam:is (valid-uuid-p (fact-id inv)))
        (fiveam:is (string/= src-id (fact-id inv)))
        (fiveam:is (string= (fact-id inv) (fact-id (first (getf res2 :facts)))) "synthesized UUID is deterministic")
        (fiveam:is (string= (iq "rust-monster") (fact-subject inv)))
        (fiveam:is (string= "eats-material" (fact-predicate inv)))
        (fiveam:is (equal (make-entity-object (iq "iron")) (fact-object inv)))
        (fiveam:is (eq :active (fact-status inv)))
        (fiveam:is (string= "inferred:inverse" (fact-asserted-by inv)))
        (fiveam:is (string= "bestiary:42" (fact-source-ref inv)))
        (fiveam:is (= 0.85d0 (fact-confidence inv)))
        (fiveam:is (engine:inferred-fact-p (engine:state-wm (engine:ensure-cluster-state kb *ic*)) inv)))
      ;; include_inferred: false hides synthesized inverses.
      (fiveam:is (zerop (getf (ask kb *ic* (list :subject "rust-monster" :predicate "eats-material")
                                   :include-inferred nil)
                              :total)))
      ;; Pattern filters: object, predicate-only, subject-only, subject_type with include_subtypes, empty pattern, limit.
      (fiveam:is (= 1 (getf (ask kb *ic* (list :object (list :entity "iron") :predicate "eats-material")) :total)))
      (fiveam:is (= 1 (getf (ask kb *ic* (list :object (list :entity "iron"))) :total)))
      (fiveam:is (= 1 (getf (ask kb *ic* (list :predicate "eats-material")) :total)))
      (fiveam:is (= 1 (getf (ask kb *ic* (list :subject "rust-monster")) :total)))
      (fiveam:is (= 1 (getf (ask kb *ic* (list :subject-type "creature" :predicate "eats-material")) :total))
                 "subject_type with include_subtypes=t matches monster subtype")
      (fiveam:is (zerop (getf (ask kb *ic* (list :subject-type "creature" :predicate "eats-material")
                                   :include-subtypes nil)
                              :total))
                 "subject_type with include_subtypes=nil excludes monster subtype")
      (fiveam:is (zerop (getf (ask kb *ic* (list :subject-type "material" :predicate "eats-material")) :total)))
      (let ((all (ask kb *ic* '()))
            (limited (ask kb *ic* '() :limit 1)))
        (fiveam:is (= 2 (getf all :total)) "empty pattern returns explicit + inferred inverse")
        (fiveam:is (= 2 (length (remove-duplicates (mapcar #'fact-id (getf all :facts)) :test #'string=))))
        (fiveam:is (= 1 (length (getf limited :facts))))
        (fiveam:is (= 2 (getf limited :total))))
      ;; Reverse direction: asserting (dragon, eats-material, gold) synthesizes (gold, eaten-by, dragon).
      (itell kb (list (iassert "dragon" "eats-material" "gold"))
             :entities (list (list :slug "dragon" :canonical-name "Dragon" :type "monster")
                             (list :slug "gold" :canonical-name "Gold" :type "material")))
      (let* ((rev (ask kb *ic* (list :subject "gold" :predicate "eaten-by")))
             (inv (first (getf rev :facts))))
        (fiveam:is (null (result-schema-errors "ask" rev)))
        (fiveam:is (= 1 (getf rev :total)))
        (fiveam:is (string= (iq "gold") (fact-subject inv)))
        (fiveam:is (string= "eaten-by" (fact-predicate inv)))
        (fiveam:is (equal (make-entity-object (iq "dragon")) (fact-object inv)))
        (fiveam:is (string= "inferred:inverse" (fact-asserted-by inv))))
      ;; Deduplication: explicitly asserting (rust-monster, eats-material, iron) yields 1 explicit fact, not 2.
      (let* ((explicit (itell kb (list (iassert "rust-monster" "eats-material" "iron")) :agent-id "curator"))
             (explicit-id (first (getf explicit :fact-ids)))
             (res (ask kb *ic* (list :subject "rust-monster" :predicate "eats-material"))))
        (fiveam:is (= 1 (getf res :total)))
        (fiveam:is (string= explicit-id (fact-id (first (getf res :facts)))))
        (fiveam:is (string= "curator" (fact-asserted-by (first (getf res :facts)))))
        (fiveam:is (= 1 (getf (ask kb *ic* (list :subject "iron" :predicate "eaten-by")) :total))))
      ;; Retracting source fact removes its inferred inverse (even with include_retracted=t).
      (let* ((told-s (itell kb (list (iassert "silver" "eaten-by" "slime"))))
             (silver-id (first (getf told-s :fact-ids))))
        (fiveam:is (= 1 (getf (ask kb *ic* (list :subject "slime" :predicate "eats-material")) :total)))
        (untell kb *ic* silver-id :reason "slimes do not eat silver" :agent-id "tester")
        (fiveam:is (zerop (getf (ask kb *ic* (list :subject "slime" :predicate "eats-material")) :total)))
        (fiveam:is (zerop (getf (ask kb *ic* (list :subject "slime" :predicate "eats-material")
                                     :include-retracted t)
                                :total))))
      ;; (:absent) and (:literal ...) facts NEVER synthesize inverses.
      (itell kb (list (list :subject "mithril" :predicate "eaten-by" :object (make-absent-object))
                      (list :subject "mithril" :predicate "tagged-as" :object (make-literal-object "legendary"))))
      (fiveam:is (zerop (getf (ask kb *ic* (list :object (list :entity "mithril") :predicate "eats-material")) :total)))
      (fiveam:is (zerop (getf (ask kb *ic* (list :predicate "tag-of")) :total)))
      (fiveam:is (zerop (getf (ask kb *ic* (list :predicate "eats-material" :object (make-absent-object))) :total)))
      (fiveam:is (= 1 (getf (ask kb *ic* (list :subject "mithril" :object (make-absent-object))) :total)))
      ;; Symmetric inverse: (hero, allied-with, dwarf) synthesizes (dwarf, allied-with, hero); self-loop does not duplicate.
      (itell kb (list (iassert "hero" "allied-with" "dwarf")
                      (iassert "hero" "allied-with" "hero")))
      (let ((dwarf-allies (ask kb *ic* (list :subject "dwarf" :predicate "allied-with")))
            (hero-allies (ask kb *ic* (list :subject "hero" :predicate "allied-with"))))
        (fiveam:is (= 1 (getf dwarf-allies :total)))
        (fiveam:is (equal (make-entity-object (iq "hero")) (fact-object (first (getf dwarf-allies :facts)))))
        (fiveam:is (= 2 (getf hero-allies :total)) "hero->dwarf and hero->hero, no duplicate self-loop"))
      ;; Multiple predicates sharing one inverse slug without clobbering, deduplicated on identical (S, P, O).
      (itell kb (list (iassert "sword" "forged-by" "smith")
                      (iassert "statue" "carved-by" "smith")
                      (iassert "sword" "carved-by" "smith")))
      (let ((crafted (ask kb *ic* (list :subject "smith" :predicate "crafted"))))
        (fiveam:is (null (result-schema-errors "ask" crafted)))
        (fiveam:is (= 2 (getf crafted :total)) "smith crafted sword (deduped) and statue")
        (fiveam:is (equal (list (iq "statue") (iq "sword"))
                          (sort (mapcar (lambda (f) (object-qid (fact-object f))) (getf crafted :facts))
                                #'string<)))))))

;;; Wave A Stage 1 tests: A1 (mutate + expected_version CAS), A2 (multi-support/unjustify/explain), A3 (rich predicate-defs)

(fiveam:test atomic-mutate-and-expected-version-cas
  (let* ((resolver (make-instance 'recording-resolver))
         (kb (computing-kb :resolver resolver))
         (v0 (engine:state-version (engine:ensure-cluster-state kb *ic*))))
    ;; Empty-facts entity creation via mutate (no dummy facts needed!)
    (let ((created (mutate kb *ic*
                           :expected-version v0
                           :agent-id "curator"
                           :entities (list (list :slug "pdp-11" :canonical-name "PDP-11"
                                                 :type "minicomputer" :summary "16-bit mini"))
                           :facts '())))
      (fiveam:is (null (result-schema-errors "mutate" created)) "~S" (result-schema-errors "mutate" created))
      (fiveam:is (equal (list (iq "pdp-11")) (getf created :created-entities)))
      (fiveam:is (null (getf created :updated-entities)))
      (fiveam:is (null (getf created :fact-ids)))
      (fiveam:is (= (1+ v0) (getf created :cluster-version)))
      (fiveam:is (member (iq "pdp-11") (recorded-noted resolver) :test #'string=)))
    ;; Empty-facts entity metadata update (without resending canonical_name)
    (let* ((v1 (engine:state-version (engine:ensure-cluster-state kb *ic*)))
           (updated (mutate kb *ic*
                            :expected-version v1
                            :agent-id "curator"
                            :entities (list (list :slug "pdp-11" :summary "Classic DEC 16-bit minicomputer")))))
      (fiveam:is (null (result-schema-errors "mutate" updated)))
      (fiveam:is (null (getf updated :created-entities)))
      (fiveam:is (equal (list (iq "pdp-11")) (getf updated :updated-entities)))
      (fiveam:is (string= "PDP-11"
                          (entity-canonical-name (engine::wm-entity (engine:state-wm (engine:ensure-cluster-state kb *ic*))
                                                                    (iq "pdp-11")))))
      (fiveam:is (string= "Classic DEC 16-bit minicomputer"
                          (entity-summary (engine::wm-entity (engine:state-wm (engine:ensure-cluster-state kb *ic*))
                                                             (iq "pdp-11"))))))
    ;; Atomic single-valued replace in ONE mutate call (with :on-conflict :reject!)
    (let* ((told (itell kb (list (iassert "pdp-11" "release-year" 1970))))
           (old-id (first (getf told :fact-ids)))
           (v2 (getf told :cluster-version))
           (replaced (mutate kb *ic*
                             :expected-version v2
                             :agent-id "curator"
                             :source-ref "handbook:rev2"
                             :untells (list (list :fact-id old-id :reason "correcting date"))
                             :facts (list (iassert "pdp-11" "release-year" 1971))
                             :on-conflict :reject))
           (new-id (first (getf replaced :fact-ids))))
      (fiveam:is (null (result-schema-errors "mutate" replaced)))
      (fiveam:is (equal (list old-id) (getf replaced :retracted)))
      (fiveam:is (null (getf replaced :cascaded)))
      (fiveam:is (eq :retracted (istatus kb old-id)))
      (fiveam:is (eq :active (istatus kb new-id)))
      (fiveam:is (null (getf replaced :active-contradictions)))
      (fiveam:is (= (1+ v2) (getf replaced :cluster-version)))
      ;; Stale expected-version immediately signals stale-cluster-version with ZERO retries on mutate/tell/untell/define-type
      (let ((retries-before (engine:kb-retry-count kb)))
        (dolist (attempt (list (lambda () (mutate kb *ic* :expected-version 0 :agent-id "c"
                                                  :entities (list (list :slug "pdp-11" :summary "stale"))))
                               (lambda () (itell kb (list (iassert "pdp-11" "word-size" 16)) :expected-version 0))
                               (lambda () (untell kb *ic* new-id :reason "stale" :agent-id "c" :expected-version 0))
                               (lambda () (engine:define-type kb *ic* "computer"
                                                              :expected-predicates (list (ipredicate "bus" :multi :entity))
                                                              :expected-version 0))))
          (let ((err (signals-condition (stale-cluster-version) (funcall attempt))))
            (fiveam:is (typep err 'stale-cluster-version))
            (fiveam:is (= 0 (stale-cluster-version-expected err)))
            (fiveam:is (= (1+ v2) (stale-cluster-version-actual err)))))
        (fiveam:is (= retries-before (engine:kb-retry-count kb))
                   "explicit expected-version never silently retries")))))

(fiveam:test multi-support-tell-unjustify-and-richer-explain
  (let ((kb (computing-kb)))
    (engine:seed-source-anchors
     kb *ic* (list (list :anchor-key "doc:a" :kind :manual-section :locator "manual#a")
                   (list :anchor-key "doc:b" :kind :manual-section :locator "manual#b"))
     :agent-id "seeder")
    (engine:define-type kb *ic* "hardware"
                        :expected-predicates (list (list :slug "made-by" :cardinality :single
                                                         :value-kind :entity :inverse "maker-of")))
    ;; Initial tell + idempotent re-tell + multi-support tells (distinct source_ref, actor, anchor)
    (let* ((t1 (itell kb (list (iassert "pdp-11" "made-by" "dec"))
                      :agent-id "alice" :source-ref "book-1" :source-anchor-keys '("doc:a")))
           (fid (first (getf t1 :fact-ids)))
           (t1-dup (itell kb (list (iassert "pdp-11" "made-by" "dec"))
                          :agent-id "alice" :source-ref "book-1" :source-anchor-keys '("doc:a")))
           (t2 (itell kb (list (iassert "pdp-11" "made-by" "dec"))
                      :agent-id "alice" :source-ref "book-2"))
           (t3 (itell kb (list (iassert "pdp-11" "made-by" "dec"))
                      :agent-id "bob" :source-ref "book-1"))
           (t4 (itell kb (list (iassert "pdp-11" "made-by" "dec"))
                      :agent-id "alice" :source-ref "book-1" :source-anchor-keys '("doc:b")))
           (justs (gethash fid (engine::wm-justifications-by-fact (engine:state-wm (engine:ensure-cluster-state kb *ic*))))))
      (fiveam:is (string= fid (first (getf t1-dup :fact-ids))))
      (fiveam:is (string= fid (first (getf t2 :fact-ids))))
      (fiveam:is (string= fid (first (getf t3 :fact-ids))))
      (fiveam:is (string= fid (first (getf t4 :fact-ids))))
      (fiveam:is (= 4 (length justs)) "identical provenance deduplicated; 3 distinct provenances added")
      ;; Add a derived rule fact depending on fid
      (let ((derived (commit-derived kb "dec" "produces" "pdp-11" (list fid))))
        ;; Richer explain: mnemonic + 3 alternatives
        (let* ((exp (explain kb *ic* fid))
               (tree (getf exp :tree))
               (alts (gethash "alternatives" tree)))
          (fiveam:is (null (result-schema-errors "explain" exp)) "~S" (result-schema-errors "explain" exp))
          (fiveam:is (stringp (gethash "mnemonic" tree)))
          (fiveam:is (= 3 (length alts)))
          (fiveam:is (every (lambda (a) (eq t (gethash "enabled" a))) alts)))
        ;; Explain on ephemeral inferred:inverse fact ID
        (let* ((inv-ask (ask kb *ic* (list :subject "dec" :predicate "maker-of")))
               (inv-fact (first (getf inv-ask :facts)))
               (inv-exp (explain kb *ic* (fact-id inv-fact)))
               (inv-tree (getf inv-exp :tree)))
          (fiveam:is (null (result-schema-errors "explain" inv-exp)) "~S" (result-schema-errors "explain" inv-exp))
          (fiveam:is (string= "rule" (gethash "support" inv-tree)))
          (fiveam:is (string= "inverse-predicate" (gethash "rule" inv-tree)))
          (fiveam:is (string= "inverse-predicate" (gethash "mnemonic" inv-tree)))
          (fiveam:is (= 1 (length (gethash "antecedents" inv-tree))))
          (fiveam:is (string= fid (gethash "fact_id" (aref (gethash "antecedents" inv-tree) 0)))))
        ;; Unjustify 3 of 4 supports: fact and derived fact stay :active!
        (let ((jids (sort (mapcar #'justification-id justs) #'string<)))
          (dolist (jid (subseq jids 0 3))
            (let ((res (unjustify kb *ic* jid :reason "revoking support" :agent-id "auditor")))
              (fiveam:is (null (result-schema-errors "unjustify" res)))
              (fiveam:is (eq :active (getf res :fact-status)))
              (fiveam:is (null (getf res :retracted-facts)))
              (fiveam:is (eq :active (istatus kb fid)))
              (fiveam:is (eq :active (istatus kb derived)))))
          ;; Unjustifying an already-disabled justification is rejected
          (signals-validation ("justification_id")
            (unjustify kb *ic* (first jids) :reason "again" :agent-id "auditor"))
          ;; Unjustify the final (4th) support: fid AND derived drop OUT (:retracted)
          (let ((final (unjustify kb *ic* (fourth jids) :reason "last source revoked" :agent-id "auditor")))
            (fiveam:is (null (result-schema-errors "unjustify" final)))
            (fiveam:is (eq :retracted (getf final :fact-status)))
            (fiveam:is (zerop (getf final :remaining-justifications)))
            (fiveam:is (equal (sort (list fid derived) #'string<) (getf final :retracted-facts)))
            (fiveam:is (eq :retracted (istatus kb fid)))
            (fiveam:is (eq :retracted (istatus kb derived))))
          ;; Subsequent tell of the same (S, P, O) restores fid AND derived back to :active!
          (let ((restored (itell kb (list (iassert "pdp-11" "made-by" "dec"))
                                 :agent-id "carol" :source-ref "book-3")))
            (fiveam:is (equal (list fid) (getf restored :fact-ids)))
            (fiveam:is (eq :active (istatus kb fid)))
            (fiveam:is (eq :active (istatus kb derived)))
            (let* ((tree (getf (explain kb *ic* fid) :tree))
                   (alts (gethash "alternatives" tree)))
              (fiveam:is (string= "book-3" (gethash "source" tree)))
              (fiveam:is (= 4 (length alts)))
              (fiveam:is (every (lambda (a) (null (gethash "enabled" a))) alts)))))))))

(fiveam:test rich-predicate-def-constraints-enforcement
  (let ((kb (computing-kb)))
    (engine:define-type kb *ic* "company" :expected-predicates (list (ipredicate "founded" :single :literal)))
    (engine:define-type kb *ic* "device"
                        :expected-predicates
                        (list (list :slug "serial" :cardinality :single :value-kind :literal
                                    :literal-datatype :string :unique t :read-only t)
                              (list :slug "tier" :cardinality :single :value-kind :literal
                                    :literal-datatype :string :allowed-values '("low" "mid" "high")
                                    :default-value "mid")
                              (list :slug "vendor" :cardinality :single :value-kind :entity
                                    :domain-types '("hardware" "device")
                                    :range-types '("company"))
                              (list :slug "cores" :cardinality :single :value-kind :literal
                                    :literal-datatype :integer)))
    ;; Reject literal_datatype on entity-valued predicate and inverse on literal-valued predicate
    (signals-validation ("literal_datatype")
      (engine:define-type kb *ic* "device"
                          :expected-predicates (list (list :slug "bad-ent" :cardinality :multi
                                                           :value-kind :entity :literal-datatype :string))))
    (signals-validation ("inverse")
      (engine:define-type kb *ic* "device"
                          :expected-predicates (list (list :slug "bad-lit" :cardinality :multi
                                                           :value-kind :literal :inverse "other"))))
    ;; Seed valid entities
    (mutate kb *ic* :agent-id "tester"
            :entities (list (list :slug "dec" :canonical-name "DEC" :type "company")
                            (list :slug "pdp-11" :canonical-name "PDP-11" :type "minicomputer")
                            (list :slug "vax" :canonical-name "VAX" :type "computer")
                            (list :slug "d1" :canonical-name "D1" :type "device")
                            (list :slug "d2" :canonical-name "D2" :type "device")))
    ;; literal-datatype enforcement
    (signals-validation ("object")
      (itell kb (list (list :subject "d1" :predicate "cores" :object (list :literal "eight")))))
    (fiveam:is (= 1 (length (getf (itell kb (list (list :subject "d1" :predicate "cores" :object (list :literal 8)))) :fact-ids))))
    ;; allowed-values enforcement
    (signals-validation ("object")
      (itell kb (list (list :subject "d1" :predicate "tier" :object (list :literal "ultra")))))
    (fiveam:is (= 1 (length (getf (itell kb (list (list :subject "d1" :predicate "tier" :object (list :literal "high")))) :fact-ids))))
    ;; domain-types & range-types enforcement (including subtype inheritance via wm-type-ancestors!)
    (signals-validation ("object") (itell kb (list (iassert "pdp-11" "vendor" "vax"))))
    (signals-validation ("subject") (itell kb (list (iassert "dec" "vendor" "dec"))))
    (fiveam:is (= 1 (length (getf (itell kb (list (iassert "pdp-11" "vendor" "dec"))) :fact-ids)))
               "minicomputer inherits hardware domain and dec matches company range")
    ;; unique-p & read-only-p enforcement
    (let* ((t1 (itell kb (list (list :subject "d1" :predicate "serial" :object (list :literal "SN-001")))))
           (sn-fid (first (getf t1 :fact-ids))))
      ;; Re-asserting identical value on d1 (multi-support) is allowed even for read-only + unique!
      (fiveam:is (equal (list sn-fid)
                        (getf (itell kb (list (list :subject "d1" :predicate "serial" :object (list :literal "SN-001")))
                                     :source-ref "audit-2")
                              :fact-ids)))
      ;; Asserting same unique value on ANOTHER entity signals uniqueness-violation
      (let ((uv (signals-condition (uniqueness-violation)
                  (itell kb (list (list :subject "d2" :predicate "serial" :object (list :literal "SN-001")))))))
        (fiveam:is (typep uv 'uniqueness-violation))
        (fiveam:is (string= "serial" (uniqueness-violation-predicate uv)))
        (fiveam:is (string= (iq "d1") (uniqueness-violation-existing-subject uv))))
      ;; Read-only rejects assigning a different value to d1 while existing fact is live
      (signals-validation ("predicate")
        (itell kb (list (list :subject "d1" :predicate "serial" :object (list :literal "SN-002")))))
      ;; Atomic mutate transferring SN-001 from d1 to d2 succeeds cleanly!
      (let ((moved (mutate kb *ic* :agent-id "admin" :source-ref "transfer"
                           :untells (list (list :fact-id sn-fid :reason "reassigned"))
                           :facts (list (list :subject "d2" :predicate "serial" :object (list :literal "SN-001"))))))
        (fiveam:is (eq :retracted (istatus kb sn-fid)))
        (fiveam:is (eq :active (istatus kb (first (getf moved :fact-ids)))))))))

;;; Wave B: B1 Multi-Triple ?var Query Engine, B2 Declarative Cluster Rules, B3 Non-Monotonic & LTMS

(defun nethack-wave-b-kb ()
  "Seed a NetHack-style knowledge base with armors, intrinsics, attacks, dragons, costs, and subtypes."
  (let ((kb (ikb)))
    (engine:create-cluster kb :id "nh" :description "NetHack Wave B" :layer-kind :general :agent-id "cat")
    (engine:define-type kb "nh" "item" :meta-kind :concept
                        :expected-predicates (list (ipredicate "cost" :single :literal)
                                                   (ipredicate "label" :single :literal)))
    (engine:define-type kb "nh" "armor" :parent-type "item" :meta-kind :concept
                        :expected-predicates (list (list :slug "grants-intrinsic" :cardinality :multi
                                                         :value-kind :entity :inverse "granted-by")
                                                   (ipredicate "ac" :single :literal)))
    (engine:define-type kb "nh" "dragon-armor" :parent-type "armor" :meta-kind :concept
                        :expected-predicates (list (ipredicate "ac" :single :literal)))
    (engine:define-type kb "nh" "monster" :meta-kind :concept
                        :expected-predicates (list (ipredicate "deals-attack" :multi :entity)
                                                   (ipredicate "conveys-intrinsic" :multi :entity)))
    (engine:define-type kb "nh" "intrinsic" :meta-kind :concept
                        :expected-predicates (list (ipredicate "blocks-attack" :multi :entity)))
    (engine:define-type kb "nh" "attack" :meta-kind :concept
                        :expected-predicates (list (ipredicate "element" :single :literal)))
    (tell kb "nh"
          (list (list :subject "red-dsm" :predicate "grants-intrinsic" :object '(:entity "fire-res"))
                (list :subject "red-dsm" :predicate "ac" :object '(:literal 9 :integer))
                (list :subject "red-dsm" :predicate "cost" :object '(:literal 1200 :integer))
                (list :subject "red-dsm" :predicate "label" :object '(:literal "Red Dragon Scale Mail" :string))
                (list :subject "silver-dsm" :predicate "grants-intrinsic" :object '(:entity "reflection"))
                (list :subject "silver-dsm" :predicate "ac" :object '(:literal 9 :integer))
                (list :subject "silver-dsm" :predicate "cost" :object '(:literal 1500 :integer))
                (list :subject "silver-dsm" :predicate "label" :object '(:literal "Silver Dragon Scale Mail" :string))
                (list :subject "cloak-mr" :predicate "grants-intrinsic" :object '(:entity "magic-res"))
                (list :subject "cloak-mr" :predicate "ac" :object '(:literal 1 :integer))
                (list :subject "cloak-mr" :predicate "cost" :object '(:literal 60 :integer))
                (list :subject "cloak-mr" :predicate "label" :object '(:literal "Cloak of Magic Resistance" :string))
                (list :subject "fire-res" :predicate "blocks-attack" :object '(:entity "fire-breath"))
                (list :subject "reflection" :predicate "blocks-attack" :object '(:entity "fire-breath"))
                (list :subject "reflection" :predicate "blocks-attack" :object '(:entity "cold-breath"))
                (list :subject "magic-res" :predicate "blocks-attack" :object '(:entity "disintegrate"))
                (list :subject "red-dragon" :predicate "deals-attack" :object '(:entity "fire-breath"))
                (list :subject "red-dragon" :predicate "conveys-intrinsic" :object '(:entity "fire-res"))
                (list :subject "silver-dragon" :predicate "deals-attack" :object '(:entity "cold-breath"))
                (list :subject "silver-dragon" :predicate "conveys-intrinsic" :object '(:absent))
                (list :subject "black-dragon" :predicate "deals-attack" :object '(:entity "disintegrate")))
          :entities (list (list :slug "red-dsm" :canonical-name "Red DSM" :type "dragon-armor")
                          (list :slug "silver-dsm" :canonical-name "Silver DSM" :type "dragon-armor")
                          (list :slug "cloak-mr" :canonical-name "Cloak of MR" :type "armor")
                          (list :slug "fire-res" :canonical-name "Fire Resistance" :type "intrinsic")
                          (list :slug "reflection" :canonical-name "Reflection" :type "intrinsic")
                          (list :slug "magic-res" :canonical-name "Magic Resistance" :type "intrinsic")
                          (list :slug "fire-breath" :canonical-name "Fire Breath" :type "attack")
                          (list :slug "cold-breath" :canonical-name "Cold Breath" :type "attack")
                          (list :slug "disintegrate" :canonical-name "Disintegration" :type "attack")
                          (list :slug "red-dragon" :canonical-name "Red Dragon" :type "monster")
                          (list :slug "silver-dragon" :canonical-name "Silver Dragon" :type "monster")
                          (list :slug "black-dragon" :canonical-name "Black Dragon" :type "monster"))
          :agent-id "cat" :source-ref "nethack-wiki" :confidence 0.9d0)
    kb))

(fiveam:test wave-b1-multi-triple-query-joins-filters-imports-and-continuations
  (let ((kb (nethack-wave-b-kb)))
    ;; 1. 2-hop join: ?armor grants ?intrinsic, ?intrinsic blocks ?attack (plus include_proofs)
    (let ((res (query kb "nh"
                      :clauses (j "[{'subject':'?armor','predicate':'grants-intrinsic','object':'?i'},
                                    {'subject':'?i','predicate':'blocks-attack','object':'?attack'}]")
                      :select '("?armor" "?attack")
                      :order-by (j "[{'var':'?armor','direction':'asc'},{'var':'?attack','direction':'asc'}]")
                      :include-proofs t)))
      (fiveam:is (null (result-schema-errors "query" res)) "~S" (result-schema-errors "query" res))
      (fiveam:is (= 4 (getf res :total)))
      (fiveam:is (equal '(("nh#cloak-mr" "nh#disintegrate")
                          ("nh#red-dsm" "nh#fire-breath")
                          ("nh#silver-dsm" "nh#cold-breath")
                          ("nh#silver-dsm" "nh#fire-breath"))
                        (mapcar (lambda (row) (list (gethash "?armor" row) (gethash "?attack" row)))
                                (getf res :bindings))))
      (let ((proof (gethash "_proof" (first (getf res :bindings)))))
        (fiveam:is (= 2 (length (gethash "fact_ids" proof))))
        (fiveam:is (= 2 (length (gethash "steps" proof))))))
    ;; 2. 3-hop join: ?armor counters ?dragon (grants-intrinsic + blocks-attack + deals-attack) via ask :clauses!
    (let ((res (ask kb "nh" nil
                    :clauses (j "[{'subject':'?armor','predicate':'grants-intrinsic','object':'?i'},
                                  {'subject':'?i','predicate':'blocks-attack','object':'?atk'},
                                  {'subject':'?dragon','predicate':'deals-attack','object':'?atk'}]")
                    :include-proofs t)))
      (fiveam:is (null (result-schema-errors "ask" res)) "~S" (result-schema-errors "ask" res))
      (fiveam:is (= 4 (getf res :total)))
      (fiveam:is (= 4 (length (getf res :bindings))))
      (fiveam:is (plusp (length (getf res :facts)))))
    ;; 3. Compound connectives: OR, NOT, OPTIONAL + missing/present/absent filters
    (let ((or-res (query kb "nh"
                         :clauses (j "[{'or':[{'subject':'?m','predicate':'deals-attack','object':'fire-breath'},
                                              {'subject':'?m','predicate':'deals-attack','object':'cold-breath'}]}]")
                         :order-by '("?m"))))
      (fiveam:is (equal '("nh#red-dragon" "nh#silver-dragon")
                        (mapcar (lambda (r) (gethash "?m" r)) (getf or-res :bindings)))))
    (let ((not-res (query kb "nh"
                          :clauses (j "[{'type':{'var':'?a','type':'armor','include_subtypes':true}},
                                        {'not':[{'subject':'?a','predicate':'grants-intrinsic','object':'fire-res'}]}]")
                          :order-by '("?a"))))
      (fiveam:is (equal '("nh#cloak-mr" "nh#silver-dsm")
                        (mapcar (lambda (r) (gethash "?a" r)) (getf not-res :bindings)))))
    (let ((opt-res (query kb "nh"
                          :clauses (j "[{'type':{'var':'?m','type':'monster'}},
                                        {'optional':[{'subject':'?m','predicate':'conveys-intrinsic','object':'?ci'}]},
                                        {'filter':{'var':'?ci','op':'missing'}}]")
                          :select '("?m"))))
      (fiveam:is (equal '("nh#black-dragon")
                        (mapcar (lambda (r) (gethash "?m" r)) (getf opt-res :bindings)))))
    ;; 4. Virtual predicates: type (include_subtypes nil), meta_kind, absent
    (fiveam:is (= 1 (getf (query kb "nh" :clauses (j "[{'type':{'var':'?a','type':'armor','include_subtypes':false}}]")) :total)))
    (fiveam:is (= 3 (getf (query kb "nh" :clauses (j "[{'type':{'var':'?a','type':'armor','include_subtypes':true}}]")) :total)))
    (fiveam:is (= 12 (getf (query kb "nh" :clauses (j "[{'meta_kind':{'var':'?x','meta_kind':'concept'}}]") :count-only t) :total)))
    (let ((abs-res (query kb "nh" :clauses (j "[{'absent':{'subject':'?m','predicate':'conveys-intrinsic'}}]"))))
      (fiveam:is (equal '("nh#silver-dragon") (mapcar (lambda (r) (gethash "?m" r)) (getf abs-res :bindings)))))
    ;; 5. Full 13 Statice/Joshua filter operators + order_by desc + limit/offset + count_only
    (let ((num-res (query kb "nh"
                          :clauses (j "[{'subject':'?a','predicate':'cost','object':'?c'},
                                        {'filter':{'var':'?c','op':'>=','value':1000}},
                                        {'filter':{'var':'?c','op':'<','value':1500}}]")
                          :select '("?a" "?c"))))
      (fiveam:is (equal '(("nh#red-dsm" 1200))
                        (mapcar (lambda (r) (list (gethash "?a" r) (gethash "?c" r))) (getf num-res :bindings)))))
    (let ((str-res (query kb "nh"
                          :clauses (j "[{'subject':'?a','predicate':'label','object':'?l'},
                                        {'filter':{'var':'?l','op':'contains','value':'dragon'}},
                                        {'filter':{'var':'?l','op':'contains-exact','value':'Dragon'}},
                                        {'filter':{'var':'?l','op':'prefix','value':'silver'}},
                                        {'filter':{'var':'?l','op':'prefix-exact','value':'Silver'}},
                                        {'filter':{'var':'?l','op':'!=','value':'Other'}},
                                        {'filter':{'var':'?l','op':'present'}}]")
                          :select '("?a"))))
      (fiveam:is (equal '("nh#silver-dsm") (mapcar (lambda (r) (gethash "?a" r)) (getf str-res :bindings)))))
    ;; Test <=, >, =, absent, present, missing via entity-predicate filters + pagination
    (let ((page (query kb "nh"
                       :clauses (j "[{'subject':'?a','predicate':'cost','object':'?c'},
                                     {'filter':{'var':'?c','op':'>','value':50}},
                                     {'filter':{'var':'?c','op':'<=','value':1500}}]")
                       :order-by (j "[{'var':'?c','direction':'desc'}]")
                       :offset 1 :limit 1)))
      (fiveam:is (= 3 (getf page :total)))
      (fiveam:is (equal '("nh#red-dsm") (mapcar (lambda (r) (gethash "?a" r)) (getf page :bindings)))))
    (let ((abs-filter (query kb "nh"
                             :clauses (j "[{'type':{'var':'?m','type':'monster'}},
                                           {'filter':{'var':'?m','predicate':'conveys-intrinsic','op':'absent'}}]"))))
      (fiveam:is (equal '("nh#silver-dragon") (mapcar (lambda (r) (gethash "?m" r)) (getf abs-filter :bindings)))))
    ;; 6. Cross-cluster include_imports
    (engine:create-cluster kb :id "nh-ext" :description "Extension" :layer-kind :general
                              :imports '("nh") :allow-draft-imports t :agent-id "cat")
    (tell kb "nh-ext" (list (list :subject "hero" :predicate "wears" :object '(:entity "nh#red-dsm")))
          :entities (list (list :slug "hero" :canonical-name "Hero"))
          :agent-id "cat" :source-ref "run")
    (let ((no-imp (query kb "nh-ext"
                         :clauses (j "[{'subject':'?h','predicate':'wears','object':'?a'},
                                       {'subject':'?a','predicate':'grants-intrinsic','object':'?i'}]")))
          (with-imp (query kb "nh-ext"
                           :clauses (j "[{'subject':'?h','predicate':'wears','object':'?a'},
                                         {'subject':'?a','predicate':'grants-intrinsic','object':'?i'}]")
                           :include-imports t)))
      (fiveam:is (= 0 (getf no-imp :total)))
      (fiveam:is (= 1 (getf with-imp :total)))
      (fiveam:is (string= "nh#fire-res" (gethash "?i" (first (getf with-imp :bindings))))))
    ;; 7. Continuation-passing ask-continuations with early exit
    (let ((visited 0)
          (first-armor nil))
      (block early
        (ask-continuations kb "nh"
                           (j "[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'}]")
                           (lambda (env proof)
                             (declare (ignore proof))
                             (incf visited)
                             (setf first-armor (cdr (assoc "?a" env :test #'string=)))
                             (return-from early))))
      (fiveam:is (= 1 visited) "continuation early exit stops immediately after 1 match")
      (fiveam:is (stringp first-armor)))))

(fiveam:test wave-b2-declarative-backward-and-forward-rules-jtms-and-nogoods
  (let ((kb (nethack-wave-b-kb)))
    ;; 1. define_rule CAS check + list_rules + undefine_rule
    (let* ((ver (engine:state-version (engine:ensure-cluster-state kb "nh")))
           (r1 (define-rule kb "nh" "armor-blocks-attack"
                            :direction :backward :importance 10
                            :body (j "[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'},
                                       {'subject':'?i','predicate':'blocks-attack','object':'?atk'}]")
                            :head (j "{'subject':'?a','predicate':'armor-blocks','object':'?atk'}")
                            :description "Lazy backward armor-blocks-attack"
                            :agent-id "author" :expected-version ver)))
      (fiveam:is (null (result-schema-errors "define_rule" r1)))
      (fiveam:is (= (1+ ver) (getf r1 :cluster-version)))
      (fiveam:is (zerop (getf r1 :derived-fact-count)) "backward rules materialize zero facts at commit")
      ;; Stale expected_version rejected!
      (fiveam:is (typep (signals-condition (stale-cluster-version)
                          (define-rule kb "nh" "other"
                                       :direction :backward
                                       :body (j "{'subject':'?x','predicate':'ac','object':'?y'}")
                                       :head (j "{'subject':'?x','predicate':'has-ac','object':'?y'}")
                                       :expected-version ver))
                        'stale-cluster-version))
      ;; Query invokes :backward rule lazily and returns structured backward-rule proof tree!
      (let ((bw-q (query kb "nh"
                         :clauses (j "[{'subject':'?a','predicate':'armor-blocks','object':'fire-breath'}]")
                         :order-by '("?a") :include-proofs t)))
        (fiveam:is (equal '("nh#red-dsm" "nh#silver-dsm")
                          (mapcar (lambda (r) (gethash "?a" r)) (getf bw-q :bindings))))
        (let* ((proof (gethash "_proof" (first (getf bw-q :bindings))))
               (step (aref (gethash "steps" proof) 0)))
          (fiveam:is (string= "backward-rule" (gethash "kind" step)))
          (fiveam:is (string= "armor-blocks-attack" (gethash "rule" step)))
          (fiveam:is (= 2 (length (gethash "antecedents" step))))
          (fiveam:is (= 2 (length (gethash "fact_ids" proof))))))
      ;; do_backward_rules=nil disables backward rule execution!
      (fiveam:is (zerop (getf (query kb "nh"
                                     :clauses (j "[{'subject':'?a','predicate':'armor-blocks','object':'fire-breath'}]")
                                     :do-backward-rules nil)
                              :total)))
      ;; Single-triple ask ALSO picks up :backward rules when include_inferred & do_backward_rules are true!
      (fiveam:is (= 2 (getf (ask kb "nh" (list :predicate "armor-blocks" :object '(:entity "fire-breath"))) :total))))
    ;; 2. Recursive :backward rule with cycle detection (cyclic taxonomy a -> b -> c -> a!)
    (tell kb "nh" (list (list :subject "n-a" :predicate "parent" :object '(:entity "n-b"))
                        (list :subject "n-b" :predicate "parent" :object '(:entity "n-c"))
                        (list :subject "n-c" :predicate "parent" :object '(:entity "n-a")))
          :agent-id "cat" :source-ref "cycle-test")
    (define-rule kb "nh" "ancestor-base" :direction :backward :importance 20
                 :body (j "{'subject':'?x','predicate':'parent','object':'?y'}")
                 :head (j "{'subject':'?x','predicate':'ancestor','object':'?y'}") :agent-id "author")
    (define-rule kb "nh" "ancestor-rec" :direction :backward :importance 10
                 :body (j "[{'subject':'?x','predicate':'ancestor','object':'?y'},
                            {'subject':'?y','predicate':'parent','object':'?z'}]")
                 :head (j "{'subject':'?x','predicate':'ancestor','object':'?z'}") :agent-id "author")
    (let ((anc (query kb "nh"
                      :clauses (j "[{'subject':'n-a','predicate':'ancestor','object':'?z'}]")
                      :order-by '("?z") :include-proofs t)))
      (fiveam:is (equal '("nh#n-a" "nh#n-b" "nh#n-c")
                        (mapcar (lambda (r) (gethash "?z" r)) (getf anc :bindings)))
                 "left-recursive backward rule over a 3-cycle terminates cleanly and finds all 3 reachable nodes"))
    ;; 3. Importance-ordered chained :forward rules + :support :rule JTMS + explain + untell/unjustify cascade!
    (define-rule kb "nh" "fwd-armor-blocks" :direction :forward :importance 20
                 :body (j "[{'subject':'?a','predicate':'grants-intrinsic','object':'?i'},
                            {'subject':'?i','predicate':'blocks-attack','object':'?atk'}]")
                 :head (j "{'subject':'?a','predicate':'fwd-blocks','object':'?atk'}")
                 :agent-id "author")
    (let ((r-chain (define-rule kb "nh" "fwd-counters-monster" :direction :forward :importance 10
                                :body (j "[{'subject':'?a','predicate':'fwd-blocks','object':'?atk'},
                                           {'subject':'?m','predicate':'deals-attack','object':'?atk'}]")
                                :head (j "{'subject':'?a','predicate':'counters-monster','object':'?m'}")
                                :agent-id "author")))
      (fiveam:is (= 8 (getf r-chain :derived-fact-count)) "4 fwd-blocks + 4 counters-monster derived facts"))
    ;; Verify derived fact has real :support :rule, propagated min confidence (0.9), and multi-hop explain() tree!
    (let* ((counters (ask kb "nh" (list :subject "red-dsm" :predicate "counters-monster")))
           (c-fact (first (getf counters :facts)))
           (exp (explain kb "nh" (fact-id c-fact)))
           (tree (getf exp :tree)))
      (fiveam:is (= 1 (getf counters :total)))
      (fiveam:is (string= "nh#red-dragon" (object-qid (fact-object c-fact))))
      (fiveam:is (= 0.9d0 (fact-confidence c-fact)))
      (fiveam:is (null (result-schema-errors "explain" exp)) "~S" (result-schema-errors "explain" exp))
      (fiveam:is (string= "rule" (gethash "support" tree)))
      (fiveam:is (string= "fwd-counters-monster" (gethash "rule" tree)))
      (fiveam:is (= 2 (length (gethash "antecedents" tree))))
      ;; One antecedent is itself a :support :rule fact from fwd-armor-blocks!
      (let ((rule-ant (find-if (lambda (n) (string= "rule" (gethash "support" n)))
                               (coerce (gethash "antecedents" tree) 'list))))
        (fiveam:is-true rule-ant "multi-hop explain shows nested fwd-armor-blocks rule derivation")
        (fiveam:is (string= "fwd-armor-blocks" (gethash "rule" rule-ant)))
        (fiveam:is (= 2 (length (gethash "antecedents" rule-ant))))))
    ;; include_inferred=nil excludes forward-derived facts!
    (fiveam:is (zerop (getf (ask kb "nh" (list :subject "red-dsm" :predicate "counters-monster") :include-inferred nil) :total)))
    ;; Unjustify premise (red-dsm grants-intrinsic fire-res) -> derived facts disappear; re-tell restores them!
    (let* ((grant-fact (first (getf (ask kb "nh" (list :subject "red-dsm" :predicate "grants-intrinsic")) :facts)))
           (grant-just (first (gethash (fact-id grant-fact)
                                       (engine::wm-justifications-by-fact (engine:state-wm (engine:ensure-cluster-state kb "nh"))))))
           (unjust (unjustify kb "nh" (justification-id grant-just) :reason "testing cascade" :agent-id "auditor")))
      (fiveam:is (eq :retracted (getf unjust :fact-status)))
      (fiveam:is (zerop (getf (ask kb "nh" (list :subject "red-dsm" :predicate "counters-monster")) :total))
                 "unjustify cascades cleanly to drop forward-derived facts")
      ;; Re-tell premise -> restores both premise and forward-derived counters-monster!
      (tell kb "nh" (list (list :subject "red-dsm" :predicate "grants-intrinsic" :object '(:entity "fire-res")))
            :agent-id "cat" :source-ref "restored-wiki" :confidence 0.8d0)
      (let ((restored (ask kb "nh" (list :subject "red-dsm" :predicate "counters-monster"))))
        (fiveam:is (= 1 (getf restored :total)) "re-telling premise restores forward-derived facts")))
    ;; 4. Non-monotonic :forward rule with :not clause + out_antecedents!
    (tell kb "nh" (list (list :subject "tweety" :predicate "is-bird" :object '(:literal t :boolean)))
          :agent-id "cat" :source-ref "birds")
    (define-rule kb "nh" "birds-fly-default" :direction :forward :importance 5
                 :body (j "[{'subject':'?x','predicate':'is-bird','object':{'literal':true}},
                            {'not':[{'subject':'?x','predicate':'is-penguin','object':{'literal':true}}]}]")
                 :head (j "{'subject':'?x','predicate':'can-fly','object':{'literal':true}}")
                 :agent-id "author")
    (fiveam:is (= 1 (getf (ask kb "nh" (list :subject "tweety" :predicate "can-fly")) :total)))
    ;; Assert exception is-penguin -> can-fly disappears!
    (let* ((exc-told (tell kb "nh" (list (list :subject "tweety" :predicate "is-penguin" :object '(:literal t :boolean)))
                           :agent-id "cat" :source-ref "zoo"))
           (exc-fid (first (getf exc-told :fact-ids))))
      (fiveam:is (zerop (getf (ask kb "nh" (list :subject "tweety" :predicate "can-fly")) :total)))
      ;; Untell exception -> can-fly comes back AND explain() records exc-fid in out_antecedents!
      (untell kb "nh" exc-fid :reason "actually a canary" :agent-id "cat")
      (let* ((fly-res (ask kb "nh" (list :subject "tweety" :predicate "can-fly")))
             (fly-fact (first (getf fly-res :facts)))
             (fly-exp (explain kb "nh" (fact-id fly-fact)))
             (outs (gethash "out_antecedents" (getf fly-exp :tree))))
        (fiveam:is (= 1 (getf fly-res :total)))
        (fiveam:is (= 1 (length outs)))
        (fiveam:is (string= exc-fid (gethash "fact_id" (aref outs 0))))))
    ;; 5. list_rules + undefine_rule + LTMS nogoods in get_gaps & explain
    (let ((listed (list-rules kb "nh" :direction :forward)))
      (fiveam:is (null (result-schema-errors "list_rules" listed)))
      (fiveam:is (= 3 (getf listed :total))))
    (let ((del (undefine-rule kb "nh" "fwd-counters-monster" :agent-id "author")))
      (fiveam:is (null (result-schema-errors "undefine_rule" del)))
      (fiveam:is (string= "fwd-counters-monster" (getf del :deleted)))
      (fiveam:is (zerop (getf (ask kb "nh" (list :subject "red-dsm" :predicate "counters-monster")) :total))))
    ;; Trigger single-valued conflict on red-dsm cost and verify LTMS nogood surfaces in get_gaps & explain!
    (let* ((c-told (tell kb "nh" (list (list :subject "red-dsm" :predicate "cost" :object '(:literal 999 :integer)))
                         :agent-id "cat" :source-ref "alt-guide"))
           (c-fid (first (getf c-told :fact-ids)))
           (gaps (get-gaps kb "nh" :kinds '("single-valued-contradiction")))
           (detail (finding-detail (first (getf gaps :findings))))
           (exp (explain kb "nh" c-fid)))
      (fiveam:is (= 2 (length (gethash "culprit_fact_ids" detail))))
      (fiveam:is (search "Nogood" (gethash "nogood_summary" detail)))
      (fiveam:is (null (result-schema-errors "explain" exp)))
      (fiveam:is (= 1 (length (getf exp :nogoods)))))))

;;; Wave C tests: delete_entity (reject vs retract), rename_entity cascade, multiple parent_types + cycle rejection,
;;; update_type preview vs apply, round-trip statice-dump & joshua-derivations with JTMS cascade!

(fiveam:test wave-c-delete-entity-reject-vs-retract-and-visibility
  (let ((kb (ikb :resolver (cartulary.lexical:make-lexical-resolver))))
    (engine:create-cluster kb :id "wc-del" :description "Wave C delete test" :layer-kind :general :agent-id "a")
    (engine:define-type kb "wc-del" "item"
                        :expected-predicates (list (list :slug "material" :cardinality :single :value-kind :literal)
                                                   (list :slug "links-to" :cardinality :multi :value-kind :entity))
                        :agent-id "a")
    (tell kb "wc-del"
          (list (list :subject "sword" :predicate "material" :object '(:literal "iron" :string))
                (list :subject "hero" :predicate "links-to" :object '(:entity "sword")))
          :entities (list (list :slug "sword" :canonical-name "Long Sword" :type "item")
                          (list :slug "shield" :canonical-name "Round Shield" :type "item")
                          (list :slug "hero" :canonical-name "Hero" :type "item"))
          :source-ref "manual" :agent-id "a")
    ;; Unreferenced entity deletes cleanly with default :on-references :reject
    (let ((del-shield (delete-entity kb "wc-del" "shield" :agent-id "a" :reason "unused")))
      (fiveam:is (null (result-schema-errors "delete_entity" del-shield)))
      (fiveam:is (string= "wc-del#shield" (getf del-shield :deleted)))
      (fiveam:is (eq t (getf del-shield :tombstoned)))
      (fiveam:is (null (getf del-shield :retracted-facts))))
    ;; Referenced entity fails with 409 entity-referenced under default :on-references :reject
    (let ((err (signals-condition (entity-referenced)
                 (delete-entity kb "wc-del" "sword" :agent-id "a"))))
      (fiveam:is (= 409 (condition-rest-status err)))
      (fiveam:is (string= "wc-del#sword" (entity-referenced-qid err)))
      (fiveam:is (= 2 (length (entity-referenced-referencing-fact-ids err)))))
    ;; With :on-references :retract, atomically retracts referencing facts AND tombstones entity
    (let ((del-sword (delete-entity kb "wc-del" "wc-del#sword"
                                    :on-references :retract :reason "removed item" :agent-id "a")))
      (fiveam:is (null (result-schema-errors "delete_entity" del-sword)))
      (fiveam:is (string= "wc-del#sword" (getf del-sword :deleted)))
      (fiveam:is (eq t (getf del-sword :tombstoned)))
      (fiveam:is (= 2 (length (getf del-sword :retracted-facts)))))
    ;; Tombstoned entities excluded by default from list_all, resolve_entity, ask, and query
    (let ((listed-default (list-all kb "wc-del" "item"))
          (listed-all (list-all kb "wc-del" "item" :include-tombstoned t)))
      (fiveam:is (= 1 (getf listed-default :total)))
      (fiveam:is (= 3 (getf listed-all :total))))
    (let ((res-default (engine:resolve-entity kb "wc-del" "Long Sword"))
          (res-all (engine:resolve-entity kb "wc-del" "Long Sword" :include-tombstoned t)))
      (fiveam:is (eq :null (getf res-default :exact)))
      (fiveam:is (null (getf res-default :candidates)))
      (fiveam:is (string= "wc-del#sword" (getf res-all :exact))))
    ;; Even with include-retracted=t, ask excludes facts on tombstoned entities unless include-tombstoned=t!
    (fiveam:is (zerop (getf (ask kb "wc-del" (list :subject "sword") :include-retracted t) :total)))
    (fiveam:is (= 1 (getf (ask kb "wc-del" (list :subject "sword") :include-retracted t :include-tombstoned t) :total)))
    ;; Query :type excludes tombstoned unless include-tombstoned=t
    (fiveam:is (= 1 (getf (query kb "wc-del" :clauses (j "[{'type':{'var':'?x','type':'item'}}]")) :total)))
    (fiveam:is (= 3 (getf (query kb "wc-del" :clauses (j "[{'type':{'var':'?x','type':'item'}}]")
                                 :include-tombstoned t) :total)))))

(fiveam:test wave-c-rename-entity-cascade
  (let ((kb (ikb :resolver (cartulary.lexical:make-lexical-resolver))))
    (engine:create-cluster kb :id "wc-ren" :description "Wave C rename test" :layer-kind :general :agent-id "a")
    (tell kb "wc-ren"
          (list (list :subject "pdp11" :predicate "made-by" :object '(:entity "dec"))
                (list :subject "unix" :predicate "ran-on" :object '(:entity "pdp11")))
          :entities (list (list :slug "pdp11" :canonical-name "PDP-11" :aliases '("minicomputer"))
                          (list :slug "dec" :canonical-name "DEC")
                          (list :slug "unix" :canonical-name "UNIX"))
          :source-ref "history" :agent-id "a")
    ;; Rename pdp11 -> pdp-11-70
    (let ((res (rename-entity kb "wc-ren" "pdp11" "pdp-11-70" :agent-id "a")))
      (fiveam:is (null (result-schema-errors "rename_entity" res)))
      (fiveam:is (string= "wc-ren#pdp11" (getf res :old-qid)))
      (fiveam:is (string= "wc-ren#pdp-11-70" (getf res :new-qid)))
      (fiveam:is (= 2 (getf res :updated-facts)))
      (fiveam:is (member "pdp11" (entity-aliases (getf res :entity)) :test #'string=))
      (fiveam:is (member "minicomputer" (entity-aliases (getf res :entity)) :test #'string=)))
    ;; All subject and object facts now reference new QID
    (fiveam:is (zerop (getf (ask kb "wc-ren" (list :subject "pdp11")) :total)))
    (fiveam:is (= 1 (getf (ask kb "wc-ren" (list :subject "pdp-11-70" :predicate "made-by")) :total)))
    (fiveam:is (= 1 (getf (ask kb "wc-ren" (list :subject "unix" :predicate "ran-on"
                                                :object '(:entity "pdp-11-70"))) :total)))
    ;; Resolver resolves BOTH old slug (now alias) and new slug to new QID
    (fiveam:is (string= "wc-ren#pdp-11-70" (getf (engine:resolve-entity kb "wc-ren" "pdp11") :exact)))
    (fiveam:is (string= "wc-ren#pdp-11-70" (getf (engine:resolve-entity kb "wc-ren" "pdp-11-70") :exact)))
    ;; Reject duplicate target & nonexistent source
    (signals-condition (duplicate-entity)
      (rename-entity kb "wc-ren" "pdp-11-70" "dec" :agent-id "a"))
    (signals-condition (entity-not-found)
      (rename-entity kb "wc-ren" "missing-slug" "fresh-slug" :agent-id "a"))))

(fiveam:test wave-c-multiple-parents-cycle-rejection-and-update-type
  (let ((kb (ikb :resolver (cartulary.lexical:make-lexical-resolver))))
    (engine:create-cluster kb :id "wc-sch" :description "Wave C schema evolution" :layer-kind :general :agent-id "a")
    ;; Build multi-parent diamond: root -> (equip, magic) -> artifact, plus legacy singular parent_type: armor -> equip
    (engine:define-type kb "wc-sch" "root"
                        :expected-predicates (list (list :slug "weight" :cardinality :single :value-kind :literal :literal-datatype :integer))
                        :agent-id "a")
    (engine:define-type kb "wc-sch" "equip" :parent-type "root"
                        :expected-predicates (list (list :slug "slot" :cardinality :single :value-kind :literal))
                        :agent-id "a")
    (engine:define-type kb "wc-sch" "magic" :parent-type "root"
                        :expected-predicates (list (list :slug "mana-cost" :cardinality :single :value-kind :literal :literal-datatype :integer))
                        :agent-id "a")
    (let ((art (engine:define-type kb "wc-sch" "artifact"
                                   :parent-types '("equip" "magic")
                                   :expected-predicates (list (list :slug "aura" :cardinality :multi :value-kind :literal))
                                   :agent-id "a")))
      (fiveam:is (equal '("aura" "mana-cost" "slot" "weight") (getf art :inherited-expected))))
    ;; Verify wm-type-ancestors & wm-type-descendants traverse BOTH parent_type and parent_types
    (let ((wm (engine:state-wm (engine:ensure-cluster-state kb "wc-sch"))))
      (fiveam:is (subsetp '("artifact" "equip" "magic" "root") (engine::wm-type-ancestors wm "artifact") :test #'string=))
      (fiveam:is (equal '("artifact" "equip" "magic" "root") (engine::wm-type-descendants wm "root")))
      (fiveam:is (equal '("artifact" "magic") (engine::wm-type-descendants wm "magic"))))
    ;; Write-time cycle rejection in define_type (self-cycle & indirect cycle)
    (signals-validation ()
      (engine:define-type kb "wc-sch" "self-loop" :parent-type "self-loop"
                          :expected-predicates (list (list :slug "p" :cardinality :multi :value-kind :literal))
                          :agent-id "a"))
    (signals-validation ()
      (engine:define-type kb "wc-sch" "root" :parent-type "artifact"
                          :expected-predicates (list (list :slug "p" :cardinality :multi :value-kind :literal))
                          :agent-id "a"))
    (signals-validation ()
      (engine:define-type kb "wc-sch" "magic" :parent-types '("root" "artifact")
                          :expected-predicates (list (list :slug "p" :cardinality :multi :value-kind :literal))
                          :agent-id "a"))
    ;; Add an artifact entity & facts to verify update_type impact report
    (tell kb "wc-sch"
          (list (list :subject "excalibur" :predicate "slot" :object '(:literal "weapon" :string))
                (list :subject "excalibur" :predicate "aura" :object '(:literal "radiant" :string)))
          :entities (list (list :slug "excalibur" :canonical-name "Excalibur" :type "artifact"))
          :source-ref "lore" :agent-id "a")
    (fiveam:is (= 1 (getf (list-all kb "wc-sch" "magic" :include-subtypes t) :total)))
    (fiveam:is (= 1 (getf (list-all kb "wc-sch" "equip" :include-subtypes t) :total)))
    ;; Write-time cycle rejection in update_type
    (signals-validation ()
      (update-type kb "wc-sch" "root" :parent-types '("artifact") :agent-id "a"))
    ;; update_type with :preview t computes diff & impact WITHOUT mutating version or schema!
    (let* ((ver-before (cluster-version (engine:find-cluster kb "wc-sch")))
           (prev (update-type kb "wc-sch" "artifact"
                              :expected-predicates (list (list :slug "lore-tag" :cardinality :single :value-kind :literal))
                              :remove-predicates '("aura")
                              :predicates (list (list :slug "slot" :description "Equipment slot name"))
                              :preview t :agent-id "a")))
      (fiveam:is (null (result-schema-errors "update_type" prev)))
      (fiveam:is (eq t (getf prev :preview)))
      (fiveam:is (eq :false (getf prev :applied)))
      (fiveam:is (= ver-before (getf prev :cluster-version)))
      (fiveam:is (= ver-before (cluster-version (engine:find-cluster kb "wc-sch"))))
      (fiveam:is (= 1 (getf prev :affected-entities)))
      (fiveam:is (= 2 (getf prev :affected-facts)))
      (fiveam:is (equalp #("lore-tag") (gethash "added_predicates" (getf prev :diff))))
      (fiveam:is (equalp #("aura") (gethash "removed_predicates" (getf prev :diff))))
      (fiveam:is (= 2 (length (gethash "predicate_changes" (getf prev :diff)))))
      (fiveam:is (equal '("lore-tag" "mana-cost" "slot" "weight") (getf prev :inherited-expected)))
      ;; Unchanged in WM after preview
      (fiveam:is (equal '("aura" "mana-cost" "slot" "weight")
                        (engine::wm-expected-predicates (engine:state-wm (engine:ensure-cluster-state kb "wc-sch")) "artifact")))
      ;; Now apply with :preview nil -> commits atomically!
      (let ((applied (update-type kb "wc-sch" "artifact"
                                  :expected-predicates (list (list :slug "lore-tag" :cardinality :single :value-kind :literal))
                                  :remove-predicates '("aura")
                                  :predicates (list (list :slug "slot" :description "Equipment slot name"))
                                  :preview nil :agent-id "a")))
        (fiveam:is (null (result-schema-errors "update_type" applied)))
        (fiveam:is (eq :false (getf applied :preview)))
        (fiveam:is (eq t (getf applied :applied)))
        (fiveam:is (= (1+ ver-before) (getf applied :cluster-version)))
        (fiveam:is (equal '("lore-tag" "mana-cost" "slot" "weight") (getf applied :inherited-expected)))
        (fiveam:is (string= "Equipment slot name"
                            (predicate-def-description
                             (engine::wm-predicate-def (engine:state-wm (engine:ensure-cluster-state kb "wc-sch")) "slot"))))))))

(fiveam:test wave-c-joshua-derivations-jtms-cascade-and-statice-roundtrip
  (let ((kb (ikb :resolver (cartulary.lexical:make-lexical-resolver))))
    (engine:create-cluster kb :id "wc-rt" :description "Wave C round-trip" :layer-kind :general :agent-id "a")
    (engine:define-type kb "wc-rt" "armor"
                        :expected-predicates (list (list :slug "grants" :cardinality :multi :value-kind :entity)
                                                   (list :slug "ac" :cardinality :single :value-kind :literal :literal-datatype :integer))
                        :agent-id "a")
    (let* ((t1 (tell kb "wc-rt"
                     (list (list :subject "red-dsm" :predicate "grants" :object '(:entity "fire-res"))
                           (list :subject "red-dsm" :predicate "ac" :object '(:literal -9 :integer))
                           (list :subject "fire-res" :predicate "blocks" :object '(:entity "fire-breath"))
                           (list :subject "red-dsm" :predicate "cursed" :object '(:literal t :boolean)))
                     :entities (list (list :slug "red-dsm" :canonical-name "Red DSM" :type "armor")
                                     (list :slug "fire-res" :canonical-name "Fire Resistance")
                                     (list :slug "fire-breath" :canonical-name "Fire Breath"))
                     :source-ref "objects.c" :agent-id "a"))
           (f-grants (first (getf t1 :fact-ids)))
           (f-blocks (third (getf t1 :fact-ids)))
           (f-cursed (fourth (getf t1 :fact-ids))))
      ;; Retract f-cursed so it is OUT (usable as an out-antecedent)
      (untell kb "wc-rt" f-cursed :reason "uncursed by scroll" :agent-id "a")
      ;; 1. Import Joshua derivations with real :support :rule + positive & out-antecedents
      (let* ((deriv-sexp (format nil "(:derived :subject \"red-dsm\" :predicate \"safely-blocks\" :object (:entity \"fire-breath\")
                                                :rule \"joshua-safe-block\" :antecedents (~S ~S)
                                                :out-antecedents (~S) :confidence 0.9)"
                                 f-grants f-blocks f-cursed))
             (imp (import-cluster kb "wc-rt" deriv-sexp :format :joshua-derivations :agent-id "joshua")))
        (fiveam:is (null (result-schema-errors "import_cluster" imp)))
        (fiveam:is (= 1 (gethash "facts" (getf imp :imported-counts))))
        (fiveam:is (= 1 (gethash "justifications" (getf imp :imported-counts))))
        (let* ((asked (ask kb "wc-rt" (list :subject "red-dsm" :predicate "safely-blocks")))
               (dfact (first (getf asked :facts)))
               (exp (explain kb "wc-rt" (fact-id dfact)))
               (tree (getf exp :tree)))
          (fiveam:is (= 1 (getf asked :total)))
          (fiveam:is (= 0.9d0 (fact-confidence dfact)))
          (fiveam:is (string= "rule" (gethash "support" tree)))
          (fiveam:is (string= "joshua-safe-block" (gethash "rule" tree)))
          (fiveam:is (= 2 (length (gethash "antecedents" tree))))
          (fiveam:is (= 1 (length (gethash "out_antecedents" tree))))
          ;; Real JTMS cascade: untell f-grants -> imported Joshua derivation cascades OUT!
          (let ((u (untell kb "wc-rt" f-grants :reason "armor destroyed" :agent-id "a")))
            (fiveam:is (member (fact-id dfact) (getf u :cascaded) :test #'string=))
            (fiveam:is (zerop (getf (ask kb "wc-rt" (list :subject "red-dsm" :predicate "safely-blocks")) :total))))))
      ;; 2. Round-trip Statice export -> statice-dump import into a fresh cluster preserves entities & active facts
      (let* ((dump (engine:export-cluster-text kb "wc-rt" :statice :profile :reified-466 :status :active))
             (imp2 (import-cluster kb "wc-rt-restored" dump :format :statice-dump :if-exists :error :agent-id "restorer")))
        (fiveam:is (null (result-schema-errors "import_cluster" imp2)))
        (fiveam:is (= 3 (gethash "entities" (getf imp2 :imported-counts))))
        (fiveam:is (= 2 (gethash "facts" (getf imp2 :imported-counts))))
        (fiveam:is (= 1 (getf (ask kb "wc-rt-restored" (list :subject "red-dsm" :predicate "ac")) :total)))
        (fiveam:is (= 1 (getf (ask kb "wc-rt-restored" (list :subject "fire-res" :predicate "blocks")) :total)))))))

(fiveam:test phase1b-source-catalog-cas-and-atomic-mutate-deletes
  ;; 1. source-catalog-cluster missing pillar defs folds them into tell/mutate WITHOUT bumping version in :before!
  (let ((kb (ikb)))
    (let* ((cid "cat-cas")
           (backend (engine:kb-backend kb))
           (cluster (make-cluster-instance :layer-kind :source-catalog :id cid :version 1
                                           :created-at "2026-12-09T20:00:00.000Z"))
           (anchor (make-instance 'source-anchor :id "01a24a3d-4a32-7000-8000-00000000f001"
                                                 :cluster-id cid :anchor-key "sec:intro"
                                                 :kind :manual-section :locator "manual:1"))
           (snap (make-cluster-snapshot :cluster cluster :anchors (list anchor))))
      ;; Replace directly in backend WITHOUT pillar definitions (version = 1)
      (replace-cluster-snapshot backend cid snap :if-exists :error)
      ;; Tell with expected-version 1 MUST succeed in ONE commit (version 1 -> 2), folding pillars in!
      (let ((res (tell kb cid
                       (list (list :subject "widget" :predicate "identity-basis" :object (list :literal "id")))
                       :entities (list (list :slug "widget" :canonical-name "Widget" :type "concept"))
                       :source-ref "manual:1"
                       :source-anchor-keys '("sec:intro")
                       :expected-version 1
                       :agent-id "cataloguer")))
        (fiveam:is (= 2 (getf res :cluster-version)))
        (let ((snap2 (load-cluster-snapshot backend cid)))
          (fiveam:is (plusp (length (snapshot-schema-cards snap2))))
          (fiveam:is (eq :concept (entity-meta-kind
                                   (find (make-qid cid "widget") (snapshot-entities snap2)
                                         :key #'entity-qid :test #'string=))))))
      ;; Also verify mutate on a pillar-less source-catalog-cluster with expected-version 1!
      (let* ((cid2 "cat-cas-mut")
             (c2 (make-cluster-instance :layer-kind :source-catalog :id cid2 :version 1
                                        :created-at "2026-12-09T20:00:00.000Z"))
             (a2 (make-instance 'source-anchor :id "01a24a3d-4a32-7000-8000-00000000f002"
                                               :cluster-id cid2 :anchor-key "sec:mut"
                                               :kind :manual-section :locator "manual:2")))
        (replace-cluster-snapshot backend cid2 (make-cluster-snapshot :cluster c2 :anchors (list a2))
                                  :if-exists :error)
        (let ((mres (mutate kb cid2
                            :expected-version 1
                            :source-ref "manual:2"
                            :source-anchor-keys '("sec:mut")
                            :entities (list (list :slug "gadget" :canonical-name "Gadget" :type "concept"))
                            :facts (list (list :subject "gadget" :predicate "identity-basis" :object (list :literal "gid")))
                            :agent-id "cataloguer")))
          (fiveam:is (= 2 (getf mres :cluster-version)))))))
  ;; 2. core:mutate with :deletes is atomic (single commit, rolls back on :reject reference conflict)
  (let ((kb (ikb)))
    (engine:create-cluster kb :id "mut-del" :layer-kind :general :agent-id "a")
    (let* ((t1 (tell kb "mut-del"
                     (list (list :subject "owner" :predicate "holds" :object (list :entity "item")))
                     :source-ref "s1" :agent-id "a"))
           (v1 (getf t1 :cluster-version)))
      ;; Mutate attempting both a new fact AND a :reject delete of referenced item fails atomically
      (fiveam:is (eq :referenced
                     (handler-case
                         (mutate kb "mut-del"
                                 :expected-version v1
                                 :source-ref "s2"
                                 :facts (list (list :subject "owner" :predicate "note" :object (list :literal "should-rollback")))
                                 :deletes (list (list :qid "item" :on-references :reject))
                                 :agent-id "a")
                       (entity-referenced () :referenced))))
      ;; Version and facts are unchanged!
      (fiveam:is (= v1 (cluster-version (engine:find-cluster kb "mut-del"))))
      (fiveam:is (zerop (getf (ask kb "mut-del" (list :subject "owner" :predicate "note")) :total)))
      ;; Atomic mutate with :retract delete commits BOTH new fact and tombstone in ONE version bump!
      (let ((m2 (mutate kb "mut-del"
                        :expected-version v1
                        :source-ref "s2"
                        :facts (list (list :subject "owner" :predicate "note" :object (list :literal "committed")))
                        :deletes (list (list :qid "item" :on-references :retract))
                        :agent-id "a")))
        (fiveam:is (= (1+ v1) (getf m2 :cluster-version)))
        (fiveam:is (= 1 (getf (ask kb "mut-del" (list :subject "owner" :predicate "note")) :total)))
        (fiveam:is (zerop (getf (ask kb "mut-del" (list :subject "owner" :predicate "holds")) :total)))))))
