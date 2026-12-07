(in-package #:cartulary.tests)

(fiveam:def-suite catalog :in cartulary)
(fiveam:in-suite catalog)

;;; Fixtures

(defparameter *cc* "source/clim-2")

(defun cq (slug) (make-qid *cc* slug))

(engine:register-competency-pack
 (make-instance 'competency-pack
                :name "catalog-test-pack"
                :questions (list (make-instance 'competency-question
                                                :id "019a0000-0000-7000-8000-0000000000ff" :domain-pack "catalog-test-pack"
                                                :cq-code "CQ-TEST" :question-text "How do splits keep the tiling?"
                                                :required-meta-kinds '(:concept :operation :invariant)))))

(defun catalog-kb (&key (packs '("catalog-test-pack")) (anchors '("clim:presentations" "clim:commands" "clim:frames")))
  (let ((kb (engine:make-kb :backend (backend-open (cartulary.memory:make-memory-backend)))))
    (engine:create-cluster kb :id *cc* :description "CLIM II" :layer-kind :source-catalog :cq-packs packs
                              :agent-id "cataloger")
    (when anchors
      (engine:seed-source-anchors kb *cc* (mapcar (lambda (key) (list :anchor-key key :kind :manual-section
                                                                      :locator (format nil "clim.html#~A" key)))
                                                  anchors)
                                  :agent-id "seeder"))
    kb))

(defun catalog (kb meta-kind slug facets &rest arguments &key (anchors '("clim:presentations")) &allow-other-keys)
  (apply #'engine:catalog-entity kb *cc* :meta-kind meta-kind :slug slug :facets facets
         :source-anchor-keys anchors :agent-id "cataloger"
         (alexandria:remove-from-plist arguments :anchors)))

(defun cstate (kb) (engine:ensure-cluster-state kb *cc*))
(defun cwm (kb) (engine:state-wm (cstate kb)))
(defun cversion (kb) (engine:state-version (cstate kb)))
(defun cfindings (kb kind) (engine::findings-of-kind (engine:state-findings (cstate kb)) kind))
(defun csubjects (kb kind) (mapcar (lambda (finding) (first (finding-subjects finding))) (cfindings kb kind)))

(defun tool-errors (tool result)
  (instance-errors (result->json result) (gw::tool-output-schema (gw::find-tool tool))))

(defun violation-of (thunk)
  (handler-case (progn (funcall thunk) nil)
    (layer-boundary-violation (condition) condition)))

(defun ctell (kb facts &key (anchors '("clim:presentations")) entities)
  (tell kb *cc* facts :source-anchor-keys anchors :entities entities :source-ref "manual" :agent-id "cataloger"))

(defun cfact (subject predicate object)
  (list :subject subject :predicate predicate
        :object (if (stringp object) (list :entity object) (list :literal object))))

(defun fact-with (kb catalog-result predicate)
  "The id of CATALOG-RESULT's first fact with PREDICATE."
  (find predicate (getf catalog-result :fact-ids)
        :key (lambda (id) (fact-predicate (engine::wm-fact (cwm kb) id))) :test #'string=))

(defun complete-concept (kb slug &rest more)
  (catalog kb :concept slug
           (append (list (cons "root" t) (cons "identity-basis" "eq identity") (cons "lifetime-owner" "the frame")
                         (cons "state-facets" (vector "visible")))
                   more)))

;;; Pillars and packs

(fiveam:test creating-a-catalog-installs-pillars-and-competency-questions
  (let* ((kb (catalog-kb :packs (list "catalog-test-pack" engine:+ui-multiplexer-pack-name+)))
         (wm (cwm kb)))
    (dolist (meta-kind engine:+pillar-meta-kinds+)
      (let ((card (engine::wm-schema-card wm (engine:pillar-type-slug meta-kind))))
        (fiveam:is (and card (eq meta-kind (schema-card-meta-kind card))))))
    (let ((mutates (engine::wm-predicate-def wm "mutates")))
      (fiveam:is (eq :multi (predicate-def-cardinality mutates)))
      (fiveam:is (eq :entity (predicate-def-value-kind mutates))))
    (fiveam:is (eq :single (predicate-def-cardinality (engine::wm-predicate-def wm "cardinality"))))
    (fiveam:is (= 8 (length (cfindings kb :unanswered-cq))))
    (fiveam:is (member "CQ-PROCESS-GEOMETRY" (mapcar (lambda (finding) (gethash "cq_code" (finding-detail finding)))
                                                     (cfindings kb :unanswered-cq))
                       :test #'string=))
    (fiveam:is (equal '(:baseline :catalog :ontology-quality) (rule-packs (engine:find-cluster kb *cc*)))))
  (signals-validation ("cq_packs")
    (engine:create-cluster (engine:make-kb :backend (backend-open (cartulary.memory:make-memory-backend)))
                           :id "source/other" :description "x" :layer-kind :source-catalog :cq-packs '("no-such-pack")))
  (let* ((backend (backend-open (cartulary.memory:make-memory-backend)))
         (kb (engine:make-kb :backend backend))
         (changeset (make-changeset :cluster-id "source/bare" :expected-version 0
                                    :cluster-record (make-cluster-instance :layer-kind :source-catalog
                                                                           :id "source/bare"))))
    (commit-changeset backend changeset)
    (engine:seed-source-anchors kb "source/bare" (list (list :anchor-key "a" :kind "source-file" :locator "a.lisp")))
    (fiveam:is (null (engine::wm-schema-card (engine:state-wm (engine:ensure-cluster-state kb "source/bare")) "concept")))
    (tell kb "source/bare" (list (list :subject "thing" :predicate "identity-basis" :object (list :literal "eq"))) :source-anchor-keys '("a") :source-ref "a.lisp")
    (fiveam:is (engine::wm-schema-card (engine:state-wm (engine:ensure-cluster-state kb "source/bare")) "concept")
               "a catalog loaded without pillar cards gets them on its first write")))

;;; Anchors

(fiveam:test seeding-anchors-and-marking-them-out-of-scope
  (let* ((kb (catalog-kb :anchors nil))
         (seeded (engine:seed-source-anchors
                  kb *cc* (list (list :anchor-key "clim:frames" :kind :manual-section :locator "clim.html#frames")
                                (list :anchor-key "clim:panes" :kind "manual-section" :locator "clim.html#panes"
                                      :title "Panes")
                                (list :anchor-key "clim:frames" :kind :manual-section :locator "dup")))))
    (fiveam:is (equal '(:inserted 2 :already-present 1 :total-uncataloged 2) seeded))
    (fiveam:is (null (tool-errors "seed_source_anchors" seeded)))
    (fiveam:is (equal '(:inserted 1 :already-present 1 :total-uncataloged 3)
                      (engine:seed-source-anchors
                       kb *cc* (j "[{'anchor_key':'clim:panes','kind':'manual-section','locator':'x'},{'anchor_key':'clim:gadgets','kind':'manual-section','locator':'clim.html#gadgets'}]"))))
    (fiveam:is (equal '("clim:frames" "clim:gadgets" "clim:panes")
                      (mapcar (lambda (finding) (gethash "anchor_key" (finding-detail finding)))
                              (cfindings kb :uncataloged-anchor))))
    (signals-validation ("anchors.kind")
      (engine:seed-source-anchors kb *cc* (list (list :anchor-key "x" :kind "chapter" :locator "x"))))
    (signals-validation ("rationale")
      (engine:mark-anchor-out-of-scope kb *cc* '("clim:gadgets") "too short"))
    (signals-validation ("anchor_keys")
      (engine:mark-anchor-out-of-scope kb *cc* '("clim:nowhere") "Not part of the multiplexer surface at all."))
    (let ((result (engine:mark-anchor-out-of-scope kb *cc* '("clim:gadgets")
                                                   "Gadgets are widget toolkit detail, not multiplexer structure."
                                                   :agent-id "reviewer")))
      (fiveam:is (equal '(:updated 1 :remaining-uncataloged 2) result))
      (fiveam:is (null (tool-errors "mark_anchor_out_of_scope" result))))
    (let ((anchor (engine::wm-anchor (cwm kb) "clim:gadgets")))
      (fiveam:is (eq :out-of-scope (source-anchor-coverage-status anchor)))
      (fiveam:is (search "widget toolkit" (source-anchor-scope-rationale anchor))))
    (let ((event (car (last (getf (engine:get-review-feed kb :cluster *cc*) :events)))))
      (fiveam:is (eq :anchor-scoped (event-kind event)))
      (fiveam:is (string= "reviewer" (event-actor event)))
      (fiveam:is (equalp #("clim:gadgets") (gethash "anchor_keys" (event-payload event)))))
    (fiveam:is (equal '(:updated 0 :remaining-uncataloged 2)
                      (engine:mark-anchor-out-of-scope kb *cc* '("clim:gadgets")
                                                       "Gadgets are widget toolkit detail, not multiplexer structure.")))))

;;; Layer 1 guards

(fiveam:test layer-one-tell-guards
  (let* ((kb (catalog-kb))
         (version (cversion kb)))
    (flet ((check (condition thunk &optional offending)
             (let ((signalled (violation-of thunk)))
               (fiveam:is (typep signalled condition) "expected ~S, got ~S" condition signalled)
               (when (and signalled offending)
                 (fiveam:is (equal offending (layer-boundary-violation-offending signalled)))))))
      (check 'missing-source-anchor (lambda () (ctell kb (list (cfact "presentation" "identity-basis" "eq")) :anchors '())))
      (check 'missing-source-anchor
             (lambda () (ctell kb (list (cfact "presentation" "identity-basis" "eq")) :anchors '("clim:unseeded")))
             "clim:unseeded")
      (check 'forbidden-predicate (lambda () (ctell kb (list (list :subject "presentation" :predicate "spike-plan" :object (list :literal "try it")))))
             "spike-plan")
      (check 'forbidden-predicate (lambda () (ctell kb (list (cfact "presentation" "realizes" "frame")))) "realizes")
      (check 'cross-layer-reference
             (lambda () (ctell kb (list (cfact "presentation" "similar-to" "source/gnu-emacs#buffer"))))
             "source/gnu-emacs#buffer")
      (check 'cross-layer-reference
             (lambda () (ctell kb (list (cfact "source/gnu-emacs#buffer" "identity-basis" "eq")))))
      (check 'missing-source-anchor (lambda () (catalog kb :concept "presentation" '() :anchors '())))
      (check 'cross-layer-reference
             (lambda () (catalog kb :concept "presentation" (list (cons "structural-relations" "source/stumpwm#window"))))))
    (fiveam:is (= version (cversion kb)) "rejected writes commit nothing")
    (let ((told (ctell kb (list (list :subject "presentation" :predicate "identity-basis" :object (list :literal "eq")))
                       :entities (list (list :slug "presentation" :canonical-name "Presentation" :type "concept")))))
      (fiveam:is (null (tool-errors "tell" told)))
      (fiveam:is (eq :cataloged (source-anchor-coverage-status (engine::wm-anchor (cwm kb) "clim:presentations")))
                 "a tell about a defined or new entity catalogs its anchors"))))

;;; catalog_entity, pillars and the typed frontier

(fiveam:test catalog-entity-validates-facets-and-spawns-typed-stubs
  (let* ((kb (catalog-kb))
         (operation (catalog kb :operation "present"
                             (j "{'typed-inputs':['presentation-type','stream'],'mutates':'output-record','preserves-invariants':['inv-identity'],'failure-or-edge-cases':'unknown type signals an error'}")
                             :canonical-name "present" :summary "Write a presentation to a stream."
                             :relations (list (list :predicate "documented-with" :target "present-to-string"))
                             :anchors '("clim:presentations" "clim:commands"))))
    (fiveam:is (null (tool-errors "catalog_entity" operation)) "~S" (tool-errors "catalog_entity" operation))
    (fiveam:is (eq :operation (entity-meta-kind (getf operation :entity))))
    (fiveam:is (string= "operation" (entity-type-slug (getf operation :entity))))
    (fiveam:is (equal (mapcar #'cq '("inv-identity" "output-record" "present-to-string" "presentation-type" "stream"))
                      (getf operation :new-frontier-stubs)))
    (fiveam:is (null (getf operation :missing-pillar-facets)))
    (fiveam:is (= 1 (getf operation :remaining-uncataloged-anchors)) "both cited anchors are now cataloged")
    (fiveam:is (= 8 (length (getf operation :fact-ids))) "five facet values, one relation, two anchored-in facts")
    (let ((frontier (get-frontier kb *cc*)))
      (fiveam:is (null (tool-errors "get_frontier" frontier)))
      (fiveam:is (equal '(("inv-identity" . "invariant") ("output-record" . "concept") ("present-to-string")
                          ("presentation-type" . "concept") ("stream" . "concept"))
                        (mapcar (lambda (stub)
                                  (cons (qid-slug (gethash "qid" stub))
                                        (nth-value 0 (gethash "inferred_meta_kind" stub))))
                                (getf frontier :stubs)))
                 "signature facets type their stubs; a free relation target stays untyped"))
    (let ((concept (catalog kb :concept "output-record" (list (cons "identity-basis" "eq identity")))))
      (fiveam:is (equal '("lifetime-owner" "state-facets" "structural-relations" "supertype")
                        (sort (copy-list (getf concept :missing-pillar-facets)) #'string<)))
      (fiveam:is (not (entity-stub-p (getf concept :entity))))
      (fiveam:is (not (member (cq "output-record") (csubjects kb :frontier-stub) :test #'string=))))
    (signals-validation ("facets") (catalog kb :concept "x" (list (cons "colour" "blue"))))
    (signals-validation ("facets") (catalog kb :concept "x" (list (cons "identity-basis" (vector "a" "b")))))
    (signals-validation ("facets") (catalog kb :relation "x" (list (cons "cardinality" "many"))))
    (signals-validation ("facets") (catalog kb :invariant "x" (list (cons "invariant-family" "vibes"))))
    (signals-validation ("facets") (catalog kb :operation "x" (list (cons "mutates" 42))))
    (signals-validation ("meta_kind") (catalog kb :scenario "x" '()))
    (signals-validation ("cluster")
      (let ((general (catalog-kb :anchors nil)))
        (engine:create-cluster general :id "notes" :description "n" :layer-kind :general)
        (engine:catalog-entity general "notes" :meta-kind :concept :slug "x" :facets '() :source-anchor-keys '("a"))))))

(fiveam:test four-pillar-completeness
  (let ((kb (catalog-kb)))
    (complete-concept kb "frame")
    (complete-concept kb "pane" (cons "supertype" "sheet"))
    (catalog kb :concept "sheet" (list (cons "root" t) (cons "identity-basis" "eq") (cons "lifetime-owner" "port")
                                       (cons "state-facets" "region")))
    (catalog kb :relation "frame-panes"
             (list (cons "domain" "frame") (cons "range" "pane") (cons "cardinality" "1:N")
                   (cons "mutability" "changes on layout switch") (cons "inverse-slug" "pane-frame")))
    (catalog kb :invariant "inv-one-frame"
             (j "{'applies-to':['pane'],'invariant-family':'exclusivity','statement':'A pane belongs to one frame.'}"))
    (catalog kb :operation "layout-frame"
             (j "{'typed-inputs':['frame'],'mutates':['pane'],'preserves-invariants':['inv-one-frame']}"))
    (let ((gaps (cfindings kb :four-pillar-gap)))
      (fiveam:is (equal (list (cq "layout-frame") (cq "sheet")) (mapcar (lambda (f) (first (finding-subjects f))) gaps))
                 "frame and pane get structure from the frame-panes relation; sheet has none")
      (fiveam:is (equalp #("failure-or-edge-cases") (gethash "facets" (finding-detail (first gaps)))))
      (fiveam:is (equalp #("structural-relations") (gethash "facets" (finding-detail (second gaps)))))
      (fiveam:is (eq :blocking (finding-severity (first gaps)))))
    (fiveam:is (null (engine:pillar-missing-facets (cwm kb) (engine::wm-entity (cwm kb) (cq "frame"))))
               "root satisfies supertype")
    (let ((told (ctell kb (list (list :subject "sheet" :predicate "state-facets" :object (list :literal "ink"))))))
      (fiveam:is (equal (list (cq "sheet"))
                        (mapcar (lambda (entry) (gethash "entity" entry)) (getf told :missing-expected-facets)))
                 "catalog tells report pillar gaps in the anti-neglect envelope")
      (fiveam:is (null (tool-errors "tell" told))))))

(fiveam:test missing-behavioral-facets-follow-supertypes
  (let ((kb (catalog-kb)))
    (complete-concept kb "displayed-object")
    (complete-concept kb "presentation" (cons "supertype" "displayed-object"))
    (flet ((missing ()
             (mapcar (lambda (finding)
                       (cons (qid-slug (first (finding-subjects finding)))
                             (coerce (gethash "missing" (finding-detail finding)) 'list)))
                     (cfindings kb :missing-behavioral-facets))))
      (fiveam:is (equal '(("displayed-object" "operation" "invariant") ("presentation" "operation" "invariant"))
                        (missing)))
      (catalog kb :operation "highlight" (list (cons "mutates" "presentation")))
      (fiveam:is (equal '(("displayed-object" "operation" "invariant") ("presentation" "invariant")) (missing)))
      (catalog kb :invariant "inv-visible" (list (cons "applies-to" "displayed-object")))
      (fiveam:is (equal '(("displayed-object" "operation")) (missing))
                 "presentation inherits the invariant through its supertype")
      (catalog kb :operation "redisplay" (list (cons "typed-inputs" "displayed-object")))
      (fiveam:is (null (missing)))
      (fiveam:is (null (cfindings kb :missing-expected-facet)) "pillar gaps are not double-reported by the baseline"))))

;;; Competency questions

(defun cq-fixture ()
  (let ((kb (catalog-kb)))
    (complete-concept kb "pane")
    (let* ((split (catalog kb :operation "split" (list (cons "typed-inputs" "pane"))))
           (invariant (catalog kb :invariant "inv-tiling" (list (cons "applies-to" "pane"))))
           (frame (catalog kb :concept "frame" (list (cons "identity-basis" "eq")))))
      (values kb (first (getf split :fact-ids)) (first (getf invariant :fact-ids)) (first (getf frame :fact-ids))))))

(fiveam:test competency-questions-need-connected-covering-subgraphs
  (multiple-value-bind (kb split-fact invariant-fact frame-fact) (cq-fixture)
    (let ((version (cversion kb)))
      (let ((disconnected (engine:resolve-competency-question kb *cc* "CQ-TEST"
                                                              :supporting-fact-ids (list split-fact frame-fact))))
        (fiveam:is (equal '(:status :unanswered :connected :false :missing-meta-kinds (:invariant)) disconnected))
        (fiveam:is (null (tool-errors "resolve_competency_question" disconnected))))
      (fiveam:is (equal '(:status :unanswered :connected t :missing-meta-kinds (:invariant))
                        (engine:resolve-competency-question kb *cc* "CQ-TEST" :supporting-fact-ids (list split-fact))))
      (fiveam:is (= version (cversion kb)) "a failed verification commits nothing"))
    (let ((answered (engine:resolve-competency-question kb *cc* "CQ-TEST"
                                                        :supporting-fact-ids (vector split-fact invariant-fact)
                                                        :agent-id "cataloger")))
      (fiveam:is (equal '(:status :answered :connected t :missing-meta-kinds ()) answered))
      (fiveam:is (null (tool-errors "resolve_competency_question" answered))))
    (let ((resolution (engine::wm-cq-resolution (cwm kb) "CQ-TEST")))
      (fiveam:is (eq :answered (cq-resolution-status resolution)))
      (fiveam:is (equal (sort (list split-fact invariant-fact) #'string<) (cq-resolution-supporting-fact-ids resolution))))
    (fiveam:is (null (cfindings kb :unanswered-cq)))
    (fiveam:is (eq :cq-resolved (event-kind (car (last (getf (engine:get-review-feed kb :cluster *cc*) :events)))))))
  (multiple-value-bind (kb split-fact) (cq-fixture)
    (signals-validation ("supporting_fact_ids")
      (engine:resolve-competency-question kb *cc* "CQ-TEST" :supporting-fact-ids (list split-fact)
                                                            :not-supported-rationale "both"))
    (signals-validation ("supporting_fact_ids") (engine:resolve-competency-question kb *cc* "CQ-TEST"))
    (signals-validation ("supporting_fact_ids")
      (engine:resolve-competency-question kb *cc* "CQ-TEST" :supporting-fact-ids (list (make-uuid-v7))))
    (signals-validation ("source_anchor_keys")
      (engine:resolve-competency-question kb *cc* "CQ-TEST" :not-supported-rationale "CLIM has no tiling."))
    (fiveam:is (typep (handler-case (engine:resolve-competency-question kb *cc* "CQ-NOPE" :supporting-fact-ids (list split-fact))
                        (not-found (condition) condition))
                      'not-found))
    (untell kb *cc* split-fact :reason "misread" :agent-id "cataloger")
    (signals-validation ("supporting_fact_ids")
      (engine:resolve-competency-question kb *cc* "CQ-TEST" :supporting-fact-ids (list split-fact)))
    (let ((unsupported (engine:resolve-competency-question kb *cc* "CQ-TEST"
                                                           :not-supported-rationale "CLIM leaves tiling to the frame manager."
                                                           :source-anchor-keys '("clim:frames"))))
      (fiveam:is (equal '(:status :not-supported-in-source :connected :false :missing-meta-kinds ()) unsupported))
      (fiveam:is (eq :not-supported-in-source (cq-resolution-status (engine::wm-cq-resolution (cwm kb) "CQ-TEST")))))))

;;; The gate

(fiveam:test catalog-gate-is-ready-only-at-four-zeros
  (let ((kb (catalog-kb :anchors '("clim:presentations" "clim:commands"))))
    (flet ((gate ()
             (let ((result (engine:check-catalog-gate kb *cc* :agent-id "gatekeeper")))
               (fiveam:is (null (tool-errors "check_catalog_gate" result)) "~S" (tool-errors "check_catalog_gate" result))
               (list (getf result :gate-status)
                     (mapcar (lambda (key) (gethash key (getf result :counters)))
                             '("uncataloged_anchors" "frontier_stubs" "four_pillar_schema_gaps"
                               "unanswered_competency_questions"))))))
      (fiveam:is (equal '(:draft (2 0 0 1)) (gate)))
      (complete-concept kb "pane" (cons "structural-relations" "window"))
      (fiveam:is (equal '(:draft (1 1 1 1)) (gate)))
      (catalog kb :concept "window" (list (cons "root" t) (cons "identity-basis" "eq") (cons "lifetime-owner" "frame")
                                          (cons "structural-relations" "pane") (cons "state-facets" "geometry")))
      (let* ((split (catalog kb :operation "split"
                             (j "{'typed-inputs':['pane'],'mutates':['window'],'preserves-invariants':['inv-tiling'],'failure-or-edge-cases':'too small to split'}")
                             :anchors '("clim:commands")))
             (tiling (catalog kb :invariant "inv-tiling"
                              (j "{'applies-to':['pane','window'],'invariant-family':'topology','statement':'Panes tile the window.'}")
                              :anchors '("clim:commands"))))
        (fiveam:is (equal '(:draft (0 0 0 1)) (gate)) "three zeros are not enough")
        (engine:resolve-competency-question kb *cc* "CQ-TEST"
                                            :supporting-fact-ids (list (fact-with kb split "typed-inputs")
                                                                       (fact-with kb tiling "applies-to"))))
      (fiveam:is (eq :draft (cluster-gate-status (engine:find-cluster kb *cc*))) "the gate only moves when checked")
      (fiveam:is (equal '(:ready (0 0 0 0)) (gate)))
      (fiveam:is (eq :ready (cluster-gate-status (engine:find-cluster kb *cc*))))
      (let ((event (car (last (getf (engine:get-review-feed kb :cluster *cc*) :events)))))
        (fiveam:is (eq :gate-changed (event-kind event)))
        (fiveam:is (string= "ready" (gethash "to" (event-payload event)))))
      (let ((version (cversion kb)))
        (fiveam:is (equal '(:ready (0 0 0 0)) (gate)))
        (fiveam:is (= version (cversion kb)) "an unchanged gate commits nothing"))
      (ctell kb (list (cfact "pane" "structural-relations" "tab")))
      (fiveam:is (equal '(:draft (0 1 0 0)) (gate)) "a regressed catalog drops back to draft")
      (let ((samples (getf (engine:check-catalog-gate kb *cc*) :blocking-samples)))
        (fiveam:is (equal (list (cq "tab")) (mapcar (lambda (f) (first (finding-subjects f))) samples)))))))
