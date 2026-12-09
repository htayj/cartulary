(in-package #:cartulary.tests)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-ext:add-package-local-nickname "ENGINE" :cartulary.engine :cartulary.tests))

(fiveam:def-suite rules :in cartulary)
(fiveam:in-suite rules)

(defparameter *rc* "historical-computing")

(defun rq (slug) (make-qid *rc* slug))

(defun rentity (slug &key type stub (meta-kind :general) (cluster-id *rc*))
  (make-entity :cluster-id cluster-id :slug slug :type-slug type :stub-p stub :meta-kind meta-kind
               :canonical-name slug))

(defun rfact (subject predicate object &key (status :active) (id (make-uuid-v7)))
  "OBJECT: a string names an entity slug or QID; anything else is a literal."
  (make-instance 'fact :id id :cluster-id *rc* :subject (resolve-ref subject *rc*) :predicate predicate
                       :object (if (stringp object)
                                   (make-entity-object (resolve-ref object *rc*))
                                   (make-literal-object object))
                       :status status))

(defun rcard (type parent &rest expected)
  (make-instance 'schema-card :cluster-id *rc* :type-slug type :parent-type-slug parent
                              :expected-predicates expected))

(defun rpredicate (slug cardinality &optional (value-kind :literal))
  (make-instance 'predicate-def :cluster-id *rc* :slug slug :cardinality cardinality :value-kind value-kind))

(defun rsnapshot (&key entities facts cards predicates)
  (make-cluster-snapshot :cluster (make-cluster-instance :layer-kind :general :id *rc* :version 1)
                         :entities entities :facts facts :schema-cards cards :predicate-defs predicates))

(defun rfindings (snapshot)
  (engine::derive-cluster-findings nil (snapshot-cluster snapshot) (engine::build-wm-index snapshot)))

(defun rkind (findings kind)
  (engine::findings-of-kind findings kind))

(defun rsubjects (findings kind)
  (mapcar (lambda (finding) (first (finding-subjects finding))) (rkind findings kind)))

(defparameter *rc-cards*
  (list (rcard "hardware" nil "made-by")
        (rcard "computer" "hardware" "release-year" "architecture")
        (rcard "minicomputer" "computer" "word-size")
        (rcard "standard" nil "published-by")))

;;; Working memory

(fiveam:test wm-index-lookups
  (let* ((made (rfact "pdp-11" "made-by" "dec"))
         (gone (rfact "pdp-11" "uses-bus" "unibus" :status :retracted))
         (wm (engine::build-wm-index
              (rsnapshot :entities (list (rentity "pdp-11" :type "minicomputer") (rentity "dec" :type "company")
                                         (rentity "vax" :type "computer") (rentity "q" :stub t))
                         :facts (list made gone (rfact "pdp-11" "word-size" 16))
                         :cards *rc-cards*))))
    (fiveam:is (string= *rc* (engine::wm-cluster-id wm)))
    (fiveam:is (eq made (engine::wm-fact wm (fact-id made))))
    (fiveam:is (eq gone (engine::wm-fact wm (fact-id gone))) "retracted facts stay addressable by id")
    (fiveam:is (equal (list made) (engine::wm-facts-about wm (rq "pdp-11") "made-by")))
    (fiveam:is (null (engine::wm-facts-about wm (rq "pdp-11") "uses-bus")) "retracted facts are not live")
    (fiveam:is (= 2 (length (engine::wm-facts-about wm (rq "pdp-11")))))
    (fiveam:is (equal (list made) (engine::wm-facts-referencing wm (rq "dec"))))
    (fiveam:is (equal '("made-by" "word-size") (sort (engine::wm-subject-predicates wm (rq "pdp-11")) #'string<)))
    (fiveam:is (equal (list (rq "q")) (mapcar #'entity-qid (engine::wm-stubs wm))))
    (fiveam:is (equal '("minicomputer" "computer" "hardware") (engine::wm-type-ancestors wm "minicomputer")))
    (fiveam:is (equal '("architecture" "made-by" "release-year" "word-size")
                      (engine::wm-expected-predicates wm "minicomputer")))
    (fiveam:is (equal '("computer" "hardware" "minicomputer") (engine::wm-type-descendants wm "hardware")))
    (fiveam:is (equal (list (rq "pdp-11") (rq "vax"))
                      (mapcar #'entity-qid (engine::wm-entities-of-type wm "computer"))))
    (fiveam:is (equal (list (rq "vax"))
                      (mapcar #'entity-qid (engine::wm-entities-of-type wm "computer" :include-subtypes nil))))
    (fiveam:is (equal (list (rq "pdp-11"))
                      (mapcar #'entity-qid (engine::wm-entities-with-term wm "PDP 11"))))
    (fiveam:is (eq wm (engine::wm-of wm)))))

(fiveam:test wm-inverse-predicates-map
  (let ((wm (engine::build-wm-index
             (rsnapshot
              :predicates (list (make-instance 'predicate-def :cluster-id *rc* :slug "eaten-by"
                                                              :cardinality :multi :value-kind :entity
                                                              :inverse-slug "eats-material")
                                (make-instance 'predicate-def :cluster-id *rc* :slug "allied-with"
                                                              :cardinality :multi :value-kind :entity
                                                              :inverse-slug "allied-with")
                                (make-instance 'predicate-def :cluster-id *rc* :slug "forged-by"
                                                              :cardinality :multi :value-kind :entity
                                                              :inverse-slug "crafted")
                                (make-instance 'predicate-def :cluster-id *rc* :slug "carved-by"
                                                              :cardinality :multi :value-kind :entity
                                                              :inverse-slug "crafted")
                                (make-instance 'predicate-def :cluster-id *rc* :slug "crafted"
                                                              :cardinality :multi :value-kind :entity
                                                              :inverse-slug "forged-by"))))))
    (fiveam:is (equal '("eats-material") (engine::wm-predicate-inverses wm "eaten-by")))
    (fiveam:is (equal '("eaten-by") (engine::wm-predicate-inverses wm "eats-material")))
    (fiveam:is (equal '("allied-with") (engine::wm-predicate-inverses wm "allied-with")))
    (fiveam:is (equal '("crafted") (engine::wm-predicate-inverses wm "forged-by")))
    (fiveam:is (equal '("crafted") (engine::wm-predicate-inverses wm "carved-by")))
    (fiveam:is (equal '("carved-by" "forged-by") (engine::wm-predicate-inverses wm "crafted")))
    (fiveam:is (null (engine::wm-predicate-inverses wm "undeclared")))))

(fiveam:test wm-schema-card-cycles-terminate
  (let ((wm (engine::build-wm-index (rsnapshot :cards (list (rcard "a" "b" "p") (rcard "b" "a" "q"))))))
    (fiveam:is (equal '("a" "b") (engine::wm-type-ancestors wm "a")))
    (fiveam:is (equal '("p" "q") (engine::wm-expected-predicates wm "a")))
    (fiveam:is (equal '("a" "b") (engine::wm-type-descendants wm "a")))))

(fiveam:test wm-layer-indexes
  (let* ((synth "synth/common-mux@rev1")
         (source (make-cluster-snapshot
                  :cluster (make-cluster-instance :layer-kind :source-catalog :id "source/gnu-emacs")
                  :entities (list (make-entity :cluster-id "source/gnu-emacs" :slug "inv-shared-buffer"
                                               :meta-kind :invariant)
                                  (make-entity :cluster-id "source/gnu-emacs" :slug "shows"
                                               :meta-kind :relation)
                                  (make-entity :cluster-id "source/gnu-emacs" :slug "buffer" :meta-kind :concept))
                  :facts (list (make-instance 'fact :id (make-uuid-v7) :cluster-id "source/gnu-emacs"
                                                    :subject "source/gnu-emacs#inv-shared-buffer"
                                                    :predicate "applies-to"
                                                    :object (make-entity-object "source/gnu-emacs#buffer"))
                               (make-instance 'fact :id (make-uuid-v7) :cluster-id "source/gnu-emacs"
                                                    :subject "source/gnu-emacs#inv-shared-buffer"
                                                    :predicate "invariant-family"
                                                    :object (make-literal-object "cardinality-sharing"))
                               (make-instance 'fact :id (make-uuid-v7) :cluster-id "source/gnu-emacs"
                                                    :subject "source/gnu-emacs#shows" :predicate "domain"
                                                    :object (make-entity-object "source/gnu-emacs#buffer"))
                               (make-instance 'fact :id (make-uuid-v7) :cluster-id "source/gnu-emacs"
                                                    :subject "source/gnu-emacs#shows" :predicate "cardinality"
                                                    :object (make-literal-object "M:N")))
                  :anchors (list (make-instance 'source-anchor :id (make-uuid-v7) :cluster-id "source/gnu-emacs"
                                                               :anchor-key "elisp:Buffers" :kind :manual-section
                                                               :locator "elisp.info#Buffers"))))
         (profile (make-instance 'synthesis-profile :id (make-uuid-v7) :synth-cluster-id synth
                                                    :profile-name "balanced" :created-at "2026-12-06T00:00:00.000Z"))
         (derivation (make-instance 'derivation :id (make-uuid-v7) :lineage-id (make-uuid-v7)
                                                :synth-cluster-id synth :profile-id (synthesis-profile-id profile)
                                                :operator :borrow :source-qids '("source/gnu-emacs#buffer")
                                                :rationale "core"))
         (alignment (make-instance 'alignment :id (make-uuid-v7) :synth-cluster-id synth
                                              :left-qid "source/gnu-emacs#buffer" :right-qid "source/clim-2#presentation"
                                              :alignment-rel :partial-analog))
         (wm (engine::build-wm-index
              (make-cluster-snapshot :cluster (make-cluster-instance :layer-kind :synthesis :id synth)
                                     :profiles (list profile) :derivations (list derivation)
                                     :alignments (list alignment))
              :imports (list source))))
    (fiveam:is (entity-p* (engine::wm-entity wm "source/gnu-emacs#buffer")))
    (fiveam:is (null (engine::wm-entity wm "source/gnu-emacs#missing")))
    (let ((emacs (engine::wm-imported wm "source/gnu-emacs")))
      (fiveam:is (eq :cardinality-sharing
                     (engine::invariant-info-family (first (engine::wm-invariants-for emacs "source/gnu-emacs#buffer")))))
      (fiveam:is (string= "M:N" (engine::relation-info-cardinality
                                 (first (engine::wm-relations-from emacs "source/gnu-emacs#buffer")))))
      (fiveam:is (equal '("elisp:Buffers")
                        (mapcar #'source-anchor-anchor-key (engine::wm-anchors-with-status emacs :uncataloged)))))
    (fiveam:is (eq profile (engine::wm-active-profile wm)))
    (fiveam:is (equal (list derivation) (engine::wm-derivations-of-source wm "source/gnu-emacs#buffer")))
    (fiveam:is (equal (list derivation) (engine::wm-lineage wm (derivation-lineage-id derivation))))
    (fiveam:is (equal (list alignment) (engine::wm-alignments-between wm "source/clim-2#presentation"
                                                                       "source/gnu-emacs#buffer")))
    (fiveam:is (equal (list alignment) (engine::wm-alignments-of wm "source/clim-2#presentation")))))

(defun entity-p* (value) (typep value 'entity))

;;; Baseline findings

(fiveam:test frontier-stub-findings
  (let* ((unibus-ref (rfact "pdp-11" "uses-bus" "unibus"))
         (qbus-ref (rfact "pdp-11" "uses-bus" "qbus"))
         (entities (list (rentity "pdp-11") (rentity "qbus" :stub t :meta-kind :concept)
                         (rentity "orphan" :stub t) (rentity "dec")))
         (findings (rfindings (rsnapshot :entities entities
                                         :facts (list unibus-ref qbus-ref (rfact "pdp-11" "made-by" "dec")
                                                      (rfact "pdp-11" "about" "books#soul-of-a-new-machine")))))
         (stubs (rkind findings :frontier-stub)))
    (fiveam:is (equal (list (rq "qbus") (rq "unibus")) (rsubjects findings :frontier-stub))
               "undefined and stub targets are frontier; orphans, defined and foreign QIDs are not")
    (fiveam:is (equalp (vector (fact-id qbus-ref)) (gethash "referenced_by" (finding-detail (first stubs)))))
    (fiveam:is (string= "concept" (gethash "inferred_meta_kind" (finding-detail (first stubs)))))
    (fiveam:is (eq 'null (gethash "inferred_meta_kind" (finding-detail (second stubs)))))
    (fiveam:is (eq :advisory (finding-severity (first stubs))))
    (let ((after-retract (rfindings (rsnapshot :entities entities
                                               :facts (list (rfact "pdp-11" "uses-bus" "unibus" :status :retracted)
                                                            qbus-ref)))))
      (fiveam:is (equal (list (rq "qbus")) (rsubjects after-retract :frontier-stub))))
    (let ((defined (rfindings (rsnapshot :entities (list* (rentity "unibus") entities)
                                         :facts (list unibus-ref)))))
      (fiveam:is (null (rkind defined :frontier-stub))))
    (let ((stub-subject (rfindings (rsnapshot :entities (list (rentity "ghost" :stub t))
                                              :facts (list (rfact "ghost" "note" 42))))))
      (fiveam:is (equal (list (rq "ghost")) (rsubjects stub-subject :frontier-stub))))))

(fiveam:test missing-expected-facet-findings-with-inheritance
  (let* ((made (rfact "pdp-11" "made-by" "dec"))
         (entities (list (rentity "pdp-11" :type "minicomputer") (rentity "dec" :type "company")
                         (rentity "x3.4" :type "standard") (rentity "vax" :type "computer" :stub t)))
         (facts (list made (rfact "pdp-11" "word-size" 16) (rfact "x3.4" "published-by" "ansi")))
         (findings (rfindings (rsnapshot :entities entities :facts facts :cards *rc-cards*))))
    (fiveam:is (equal (list (rq "pdp-11")) (rsubjects findings :missing-expected-facet))
               "untyped-card, complete and stub entities produce no facet findings")
    (let ((detail (finding-detail (first (rkind findings :missing-expected-facet)))))
      (fiveam:is (string= "minicomputer" (gethash "type" detail)))
      (fiveam:is (equalp #("architecture" "release-year") (gethash "predicates" detail))
                 "inherited computer facets are expected of a minicomputer"))
    (let* ((retracted (rfindings (rsnapshot :entities entities :cards *rc-cards*
                                            :facts (list (rfact "pdp-11" "made-by" "dec" :status :retracted)
                                                         (rfact "pdp-11" "word-size" 16)))))
           (detail (finding-detail (first (rkind retracted :missing-expected-facet)))))
      (fiveam:is (equalp #("architecture" "made-by" "release-year") (gethash "predicates" detail))
                 "a retracted fact does not satisfy a facet"))
    (let ((complete (rfindings (rsnapshot :entities (list (rentity "pdp-11" :type "minicomputer"))
                                          :cards *rc-cards*
                                          :facts (list (rfact "pdp-11" "made-by" "dec")
                                                       (rfact "pdp-11" "word-size" 16)
                                                       (rfact "pdp-11" "release-year" 1970 :status :disputed)
                                                       (rfact "pdp-11" "architecture" "pdp-11-isa"))))))
      (fiveam:is (null (rkind complete :missing-expected-facet)) "disputed facts still count as present"))))

(fiveam:test taxonomy-root-suppresses-missing-supertype-and-is-a
  (let* ((cards (list (rcard "monster" nil "supertype" "hp")
                      (rcard "taxon" nil "is-a")))
         (entities (list (rentity "monster-root" :type "monster")
                         (rentity "goblin" :type "monster")
                         (rentity "lonely-monster" :type "monster")
                         (rentity "object-root" :type "monster")
                         (rentity "sword" :type "monster")
                         (rentity "taxon-root" :type "taxon")
                         (rentity "taxon-child" :type "taxon")
                         (rentity "retracted-root" :type "taxon")
                         (rentity "retracted-child" :type "taxon")
                         (rentity "unrelated-root" :type "taxon")))
         (facts (list (rfact "monster-root" "hp" 100)
                      (rfact "goblin" "supertype" "monster-root")
                      (rfact "sword" "supertype" "object-root")
                      (rfact "sword" "hp" 10)
                      (rfact "taxon-child" "is-a" "taxon-root")
                      (rfact "retracted-child" "is-a" "retracted-root" :status :retracted)
                      (rfact "taxon-child" "related-to" "unrelated-root")))
         (findings (rfindings (rsnapshot :entities entities :facts facts :cards cards)))
         (missing (rkind findings :missing-expected-facet)))
    (flet ((predicates-for (slug)
             (let ((f (find (rq slug) missing :key (lambda (x) (first (finding-subjects x))) :test #'string=)))
               (and f (gethash "predicates" (finding-detail f))))))
      (fiveam:is (null (predicates-for "monster-root"))
                 "taxonomy root with incoming supertype and satisfied hp has no missing facets")
      (fiveam:is (equalp #("hp") (predicates-for "object-root"))
                 "taxonomy root suppresses supertype but still flags other missing predicates")
      (fiveam:is (equalp #("hp") (predicates-for "goblin")))
      (fiveam:is (equalp #("hp" "supertype") (predicates-for "lonely-monster"))
                 "entity with no outgoing or incoming supertype is still flagged")
      (fiveam:is (null (predicates-for "taxon-root"))
                 "taxonomy root with incoming live is-a suppresses missing is-a")
      (fiveam:is (equalp #("is-a") (predicates-for "retracted-root"))
                 "retracted incoming is-a does not qualify as a taxonomy root")
      (fiveam:is (equalp #("is-a") (predicates-for "unrelated-root"))
                 "non-taxonomy incoming predicate does not suppress missing is-a"))))

(fiveam:test single-valued-contradiction-findings
  (let* ((predicates (list (rpredicate "release-year" :single) (rpredicate "made-by" :single :entity)
                           (rpredicate "runs-os" :multi :entity)))
         (y1970 (rfact "pdp-11" "release-year" 1970))
         (y1970b (rfact "pdp-11" "release-year" 1970 :status :disputed))
         (y1971 (rfact "pdp-11" "release-year" 1971 :status :disputed))
         (entities (list (rentity "pdp-11") (rentity "dec") (rentity "digital") (rentity "rt-11") (rentity "rsx-11")))
         (multi (list (rfact "pdp-11" "runs-os" "rt-11") (rfact "pdp-11" "runs-os" "rsx-11"))))
    (fiveam:is (null (rkind (rfindings (rsnapshot :entities entities :predicates predicates
                                                  :facts (list* y1970 y1970b multi)))
                            :single-valued-contradiction))
               "equal values and multi-valued predicates do not conflict")
    (let* ((findings (rfindings (rsnapshot :entities entities :predicates predicates
                                           :facts (list* y1970 y1970b y1971 multi))))
           (conflicts (rkind findings :single-valued-contradiction))
           (detail (finding-detail (first conflicts))))
      (fiveam:is (= 1 (length conflicts)))
      (fiveam:is (equal (list (rq "pdp-11")) (finding-subjects (first conflicts))))
      (fiveam:is (eq :blocking (finding-severity (first conflicts))))
      (fiveam:is (string= "release-year" (gethash "predicate" detail)))
      (fiveam:is (equalp (coerce (sort (mapcar #'fact-id (list y1970 y1970b y1971)) #'string<) 'vector)
                         (gethash "fact_ids" detail)))
      (fiveam:is (equal '(1970 1971) (map 'list (lambda (v) (gethash "literal" v)) (gethash "values" detail)))))
    (fiveam:is (null (rkind (rfindings (rsnapshot :entities entities :predicates predicates
                                                  :facts (list y1970 (rfact "pdp-11" "release-year" 1971
                                                                            :status :retracted))))
                            :single-valued-contradiction))
               "retracting one side resolves the contradiction")
    (let ((entity-conflict (rfindings (rsnapshot :entities entities :predicates predicates
                                                 :facts (list (rfact "pdp-11" "made-by" "dec")
                                                              (rfact "pdp-11" "made-by" "digital"))))))
      (fiveam:is (equal (list (list (rq "dec")) (list (rq "digital")))
                        (map 'list (lambda (v) (list (gethash "entity" v)))
                             (gethash "values" (finding-detail (first (rkind entity-conflict :single-valued-contradiction))))))))))

;;; Findings plumbing

(defclass rules-probe-cluster (general-cluster) ())

(defmethod rule-packs append ((cluster rules-probe-cluster))
  '(:rules-probe))

(engine::define-finding-rule probe-everything-is-a-gap (wm :pack :rules-probe)
  (list (engine::make-finding* :four-pillar-gap (engine::wm-cluster-id wm) (list (rq "pdp-11")))
        (engine::make-finding* :four-pillar-gap (engine::wm-cluster-id wm) (list (rq "pdp-11")))))

(fiveam:test rule-packs-drive-derive-findings
  (let* ((snapshot (rsnapshot :entities (list (rentity "pdp-11")) :facts (list (rfact "pdp-11" "uses-bus" "unibus"))))
         (wm (engine::build-wm-index snapshot))
         (probe (make-instance 'rules-probe-cluster :id *rc*)))
    (fiveam:is (equal '(engine::dangling-stub-frontier engine::missing-expected-facets
                        engine::single-valued-contradictions engine::absence-contradictions
                        engine::uncataloged-anchor-coverage)
                      (engine::pack-rules :baseline)))
    (fiveam:is (equal '(:frontier-stub) (mapcar #'finding-kind (rfindings snapshot))))
    (fiveam:is (equal '(:frontier-stub :four-pillar-gap)
                      (mapcar #'finding-kind (engine::derive-cluster-findings nil probe wm)))
               "pack rules run and duplicates collapse")
    (fiveam:is (null (derive-findings nil (snapshot-cluster snapshot) nil)) "no working memory, no findings")))

(fiveam:test findings-sorting-counting-filtering
  (let* ((findings (rfindings (rsnapshot :entities (list (rentity "pdp-11" :type "minicomputer")
                                                         (rentity "vax" :type "computer"))
                                         :cards *rc-cards*
                                         :predicates (list (rpredicate "release-year" :single))
                                         :facts (list (rfact "pdp-11" "uses-bus" "unibus")
                                                      (rfact "vax" "release-year" 1977)
                                                      (rfact "vax" "release-year" 1978)))))
         (shuffled (reverse findings)))
    (fiveam:is (equal (mapcar #'engine::finding-identity findings)
                      (mapcar #'engine::finding-identity (engine::normalize-findings (append shuffled shuffled)))))
    (fiveam:is (equal '(:missing-expected-facet :missing-expected-facet :frontier-stub :single-valued-contradiction)
                      (mapcar #'finding-kind findings))
               "kinds follow +finding-kinds+ order")
    (fiveam:is (equal '((:missing-expected-facet . 2) (:frontier-stub . 1) (:single-valued-contradiction . 1))
                      (engine::finding-counts findings)))
    (let ((counts (engine::finding-counts-json findings)))
      (fiveam:is (= 2 (gethash "missing-expected-facet" counts)))
      (fiveam:is (null (instance-errors (result->json (list :findings findings :counts counts))
                                        (gw::tool-output-schema (gw::find-tool "get_gaps"))))))
    (fiveam:is (equal '(:single-valued-contradiction)
                      (mapcar #'finding-kind (engine::filter-findings findings :kinds '(:single-valued-contradiction)))))
    (let ((wm (engine::build-wm-index (rsnapshot :entities (list (rentity "pdp-11" :type "minicomputer")
                                                                 (rentity "vax" :type "computer"))
                                                 :cards *rc-cards*))))
      (fiveam:is (equal (list (rq "vax")) (engine::target-subjects wm "vax")))
      (fiveam:is (equal (list (rq "vax")) (engine::target-subjects wm (rq "vax"))))
      (fiveam:is (equal (list (rq "pdp-11") (rq "vax")) (engine::target-subjects wm "computer")))
      (fiveam:is (equal (list (rq "unibus")) (engine::target-subjects wm "unibus")))
      (fiveam:is (equal '(:missing-expected-facet :single-valued-contradiction)
                        (mapcar #'finding-kind (engine::findings-for-target wm findings "vax"))))
      (fiveam:is (= 3 (length (engine::findings-for-target wm findings "computer")))))))

(fiveam:test anti-neglect-envelope-matches-tell-schema
  (let* ((findings (rfindings (rsnapshot :entities (list (rentity "pdp-11" :type "minicomputer")
                                                         (rentity "vax" :type "computer"))
                                         :cards *rc-cards*
                                         :predicates (list (rpredicate "release-year" :single))
                                         :facts (list (rfact "pdp-11" "uses-bus" "unibus")
                                                      (rfact "vax" "release-year" 1977)
                                                      (rfact "vax" "release-year" 1978)))))
         (duplicate (engine::possible-duplicate-entry
                     "PDP 11" (list (make-instance 'candidate :qid (rq "pdp-11") :score 0.92 :match-kind :trigram))))
         (scoped (engine::anti-neglect-envelope findings :subjects (list (rq "pdp-11") (rq "unibus"))
                                                         :possible-duplicates (list duplicate)))
         (everything (engine::anti-neglect-envelope findings)))
    (fiveam:is (equal (list (rq "unibus")) (getf scoped :frontier-stubs)))
    (fiveam:is (equal (list (rq "pdp-11"))
                      (mapcar (lambda (o) (gethash "entity" o)) (getf scoped :missing-expected-facets))))
    (fiveam:is (null (getf scoped :active-contradictions)))
    (fiveam:is (= 1 (length (getf everything :active-contradictions))))
    (fiveam:is (= 2 (length (getf everything :missing-expected-facets))))
    (dolist (envelope (list scoped everything))
      (let ((result (result->json (append (list :fact-ids (list (make-uuid-v7)) :created-entities nil
                                                :cluster-version 2)
                                          envelope))))
        (fiveam:is (null (instance-errors result (gw::tool-output-schema (gw::find-tool "tell"))))
                   "~S" (instance-errors result (gw::tool-output-schema (gw::find-tool "tell"))))))))

;;; Scale: 1,000 entities, ~5,000 facts

(defun scale-snapshot ()
  (let* ((types '("hardware" "computer" "minicomputer" "mainframe" "workstation"
                  "peripheral" "bus" "standard" "company" "software"))
         (cards (list (rcard "hardware" nil "made-by")
                      (rcard "computer" "hardware" "release-year" "architecture")
                      (rcard "minicomputer" "computer" "word-size")
                      (rcard "mainframe" "computer" "word-size")
                      (rcard "workstation" "computer" "display")
                      (rcard "peripheral" "hardware" "interface")
                      (rcard "bus" nil "width")
                      (rcard "standard" nil "published-by")
                      (rcard "company" nil "founded")
                      (rcard "software" nil "written-in")))
         (predicates (list (rpredicate "release-year" :single) (rpredicate "word-size" :single)
                           (rpredicate "made-by" :single :entity) (rpredicate "related-to" :multi :entity)))
         (entities (loop for i below 1000
                         collect (rentity (format nil "e~D" i) :type (nth (mod i 10) types)
                                          :stub (< 950 i))))
         (facts (loop for i below 1000
                      for slug = (format nil "e~D" i)
                      collect (rfact slug "made-by" (format nil "e~D" (* 10 (mod (* 7 i) 100))))
                      collect (rfact slug "release-year" (+ 1950 (mod i 40)))
                      collect (rfact slug "related-to" (format nil "e~D" (mod (* 31 i) 1000)))
                      collect (rfact slug "word-size" (* 8 (1+ (mod i 8))))
                      collect (if (zerop (mod i 20))
                                  (rfact slug "release-year" (+ 1951 (mod i 40)) :status :disputed)
                                  (rfact slug "related-to" (format nil "undefined-~D" (mod i 50)))))))
    (rsnapshot :entities entities :facts facts :cards cards :predicates predicates)))

(fiveam:test thousand-entity-load-and-derive-under-ten-milliseconds
  (let* ((snapshot (scale-snapshot))
         (cluster (snapshot-cluster snapshot))
         (runs 30)
         (findings nil))
    (fiveam:is (= 5000 (length (snapshot-facts snapshot))))
    (dotimes (i 5)
      (setf findings (engine::derive-cluster-findings nil cluster (engine::build-wm-index snapshot))))
    (sb-ext:gc :full t)
    (let ((timings (loop repeat runs
                         collect (let ((start (get-internal-real-time)))
                                   (engine::derive-cluster-findings nil cluster (engine::build-wm-index snapshot))
                                   (/ (- (get-internal-real-time) start) (/ internal-time-units-per-second 1000))))))
      (let ((median (nth (floor runs 2) (sort timings #'<))))
        (format t "~&    wm-index build + baseline derive, 1,000 entities / 5,000 facts: median ~,2F ms, max ~,2F ms~%"
                median (reduce #'max timings))
        (fiveam:is (< median 10) "median ~,2F ms" median)))
    (fiveam:is (= 50 (count-if (lambda (f) (search "#undefined-" (first (finding-subjects f))))
                               (rkind findings :frontier-stub))))
    (fiveam:is (= 50 (length (rkind findings :single-valued-contradiction))))
    (fiveam:is (plusp (length (rkind findings :missing-expected-facet))))))

(fiveam:test thousand-fact-wm-build-under-three-milliseconds
  (let* ((full (scale-snapshot))
         (snapshot (rsnapshot :entities (subseq (snapshot-entities full) 0 200)
                              :facts (subseq (snapshot-facts full) 0 1000)
                              :cards (snapshot-schema-cards full)
                              :predicates (snapshot-predicate-defs full)))
         (runs 50))
    (dotimes (i 5) (engine::build-wm-index snapshot))
    (sb-ext:gc :full t)
    (let* ((start (get-internal-real-time))
           (_ (dotimes (i runs) (engine::build-wm-index snapshot)))
           (mean (/ (- (get-internal-real-time) start) (/ internal-time-units-per-second 1000) runs)))
      (declare (ignore _))
      (format t "~&    wm-index build, 1,000 facts: mean ~,3F ms over ~D builds~%" mean runs)
      (fiveam:is (< mean 3) "mean ~,3F ms" mean))))

(fiveam:test absent-object-facets-contradictions-and-opt-in-anchors
  (let* ((cards (list (rcard "monster" nil "resistant-to" "boss-of")))
         (predicates (list (rpredicate "resistant-to" :multi :entity)
                           (rpredicate "boss-of" :single :entity)))
         (goblin (rentity "goblin" :type "monster"))
         (absent-res (make-instance 'fact :id (make-uuid-v7) :cluster-id *rc*
                                          :subject (rq "goblin") :predicate "resistant-to"
                                          :object (make-absent-object)))
         (absent-boss (make-instance 'fact :id (make-uuid-v7) :cluster-id *rc*
                                           :subject (rq "goblin") :predicate "boss-of"
                                           :object (make-absent-object)))
         (pos-res (rfact "goblin" "resistant-to" "fire"))
         (pos-boss (rfact "goblin" "boss-of" "orc")))
    ;; Canonical object keys are disjoint across absent, entity, and literal.
    (fiveam:is (string= "A" (engine::fact-object-key absent-res)))
    (fiveam:is (alexandria:starts-with-subseq "E:" (engine::fact-object-key pos-res)))
    (fiveam:is (alexandria:starts-with-subseq "L:" (engine::fact-object-key (rfact "goblin" "hp" 7))))
    ;; Live (:absent) facts satisfy expected facets and never spawn frontier stubs.
    (let ((clean (rfindings (rsnapshot :entities (list goblin) :cards cards :predicates predicates
                                       :facts (list absent-res absent-boss)))))
      (fiveam:is (null (rkind clean :missing-expected-facet)))
      (fiveam:is (null (rkind clean :frontier-stub)))
      (fiveam:is (null (rkind clean :absence-contradiction)))
      (fiveam:is (null (rkind clean :single-valued-contradiction))))
    ;; Absent + positive on multi-valued predicate emits :blocking :absence-contradiction.
    (let* ((findings (rfindings (rsnapshot :entities (list goblin (rentity "fire")) :cards cards :predicates predicates
                                           :facts (list absent-res absent-boss pos-res))))
           (abs-conflicts (rkind findings :absence-contradiction)))
      (fiveam:is (= 1 (length abs-conflicts)))
      (fiveam:is (eq :blocking (finding-severity (first abs-conflicts))))
      (fiveam:is (equal (list (rq "goblin")) (finding-subjects (first abs-conflicts))))
      (fiveam:is (string= "resistant-to" (gethash "predicate" (finding-detail (first abs-conflicts)))))
      (fiveam:is (= 1 (length (getf (engine::anti-neglect-envelope findings) :active-contradictions)))))
    ;; Absent + single positive on single-valued predicate emits :absence-contradiction without double-flagging :single-valued-contradiction.
    (let ((findings (rfindings (rsnapshot :entities (list goblin (rentity "orc")) :cards cards :predicates predicates
                                          :facts (list absent-res absent-boss pos-boss)))))
      (fiveam:is (= 1 (length (rkind findings :absence-contradiction))))
      (fiveam:is (null (rkind findings :single-valued-contradiction))))
    ;; Opt-in source anchors on a general cluster emit :advisory :uncataloged-anchor findings.
    (let* ((a1 (make-instance 'source-anchor :id (make-uuid-v7) :cluster-id *rc*
                                             :anchor-key "sym:goblin" :kind :package-symbol
                                             :locator "monsters.lisp:10"))
           (a2 (make-instance 'source-anchor :id (make-uuid-v7) :cluster-id *rc*
                                             :anchor-key "sym:orc" :kind :package-symbol
                                             :locator "monsters.lisp:20" :coverage-status :cataloged))
           (snap (make-cluster-snapshot :cluster (make-cluster-instance :layer-kind :general :id *rc* :version 1)
                                        :anchors (list a1 a2)))
           (findings (rfindings snap))
           (uncat (rkind findings :uncataloged-anchor)))
      (fiveam:is (= 1 (length uncat)))
      (fiveam:is (eq :advisory (finding-severity (first uncat))))
      (fiveam:is (string= "sym:goblin" (gethash "anchor_key" (finding-detail (first uncat))))))))

(fiveam:test advisory-schema-and-inverse-predicate-lints
  ;; Dangling inverse + non-bijective inverse (multiple-inverses and asymmetric-inverse)
  (let* ((preds (list (make-instance 'predicate-def :cluster-id *rc* :slug "eaten-by"
                                                    :cardinality :multi :value-kind :entity
                                                    :inverse-slug "eats-material")
                      (make-instance 'predicate-def :cluster-id *rc* :slug "forged-by"
                                                    :cardinality :multi :value-kind :entity
                                                    :inverse-slug "crafted")
                      (make-instance 'predicate-def :cluster-id *rc* :slug "carved-by"
                                                    :cardinality :multi :value-kind :entity
                                                    :inverse-slug "crafted")
                      (make-instance 'predicate-def :cluster-id *rc* :slug "crafted"
                                                    :cardinality :multi :value-kind :entity
                                                    :inverse-slug "forged-by")
                      (make-instance 'predicate-def :cluster-id *rc* :slug "allied-with"
                                                    :cardinality :multi :value-kind :entity
                                                    :inverse-slug "allied-with")))
         (findings (rfindings (rsnapshot :predicates preds)))
         (dangling (rkind findings :dangling-inverse-predicate))
         (non-bij (rkind findings :non-bijective-inverse-predicate)))
    (fiveam:is (= 1 (length dangling)))
    (fiveam:is (eq :advisory (finding-severity (first dangling))))
    (fiveam:is (string= "eaten-by" (gethash "predicate" (finding-detail (first dangling)))))
    (fiveam:is (string= "eats-material" (gethash "inverse" (finding-detail (first dangling)))))
    (fiveam:is (= 2 (length non-bij)) "multiple-inverses on crafted + asymmetric carved-by->crafted->forged-by")
    (fiveam:is (every (lambda (f) (eq :advisory (finding-severity f))) non-bij)))
  ;; Clean bijection produces zero inverse lints
  (let* ((clean-preds (list (make-instance 'predicate-def :cluster-id *rc* :slug "contains"
                                                          :cardinality :multi :value-kind :entity
                                                          :inverse-slug "contained-in")
                            (make-instance 'predicate-def :cluster-id *rc* :slug "contained-in"
                                                          :cardinality :single :value-kind :entity
                                                          :inverse-slug "contains")))
         (findings (rfindings (rsnapshot :predicates clean-preds))))
    (fiveam:is (null (rkind findings :dangling-inverse-predicate)))
    (fiveam:is (null (rkind findings :non-bijective-inverse-predicate))))
  ;; Polymorphic literal predicate
  (let* ((findings (rfindings (rsnapshot :entities (list (rentity "a") (rentity "b"))
                                         :facts (list (rfact "a" "weight" 10)
                                                      (make-instance 'fact :id (make-uuid-v7) :cluster-id *rc*
                                                                           :subject (rq "b") :predicate "weight"
                                                                           :object (make-literal-object "heavy"))
                                                      (rfact "a" "score" 1)
                                                      (rfact "b" "score" 1.5d0)))))
         (poly (rkind findings :polymorphic-literal-predicate)))
    (fiveam:is (= 1 (length poly)))
    (fiveam:is (string= "weight" (gethash "predicate" (finding-detail (first poly)))))
    (fiveam:is (equalp #("number" "string") (gethash "datatypes" (finding-detail (first poly))))))
  ;; Undeclared predicate fires on ontology clusters with predicate-defs, not on legacy :general clusters
  (let* ((preds (list (rpredicate "declared-p" :multi :literal)))
         (ent (make-entity :cluster-id *rc* :slug "concept-a" :meta-kind :concept :summary "A concept"))
         (findings (rfindings (rsnapshot :entities (list ent)
                                         :predicates preds
                                         :facts (list (make-instance 'fact :id (make-uuid-v7) :cluster-id *rc*
                                                                           :subject (rq "concept-a") :predicate "declared-p"
                                                                           :object (make-literal-object "ok"))
                                                      (make-instance 'fact :id (make-uuid-v7) :cluster-id *rc*
                                                                           :subject (rq "concept-a") :predicate "ad-hoc-rel"
                                                                           :object (make-literal-object "oops"))))))
         (undecl (rkind findings :undeclared-predicate)))
    (fiveam:is (= 1 (length undecl)))
    (fiveam:is (eq :advisory (finding-severity (first undecl))))
    (fiveam:is (string= "ad-hoc-rel" (gethash "predicate" (finding-detail (first undecl)))))
    (fiveam:is (= 1 (gethash "fact_count" (finding-detail (first undecl)))))))

(fiveam:test ltms-cluster-contradiction-analyzer-extracts-culprits
  ;; Single-valued conflict where one conflicting fact is derived via :support :rule from premise p-root
  (let* ((preds (list (rpredicate "release-year" :single)))
         (p-root (rfact "pdp-11" "series" "pdp"))
         (f-1970 (rfact "pdp-11" "release-year" 1970 :status :disputed))
         (f-1971 (rfact "pdp-11" "release-year" 1971 :status :disputed))
         (f-abs  (make-instance 'fact :id (make-uuid-v7) :cluster-id *rc*
                                      :subject (rq "pdp-11") :predicate "uses-bus"
                                      :object (make-absent-object)))
         (f-bus  (rfact "pdp-11" "uses-bus" "unibus"))
         (j-root (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id p-root) :support :source))
         (j-1970 (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id f-1970)
                                               :support :rule :rule-name "infer-year"
                                               :antecedents (list (fact-id p-root))))
         (j-1971 (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id f-1971) :support :source))
         (snap (make-cluster-snapshot :cluster (make-cluster-instance :layer-kind :general :id *rc* :version 1)
                                      :entities (list (rentity "pdp-11") (rentity "unibus"))
                                      :facts (list p-root f-1970 f-1971 f-abs f-bus)
                                      :justifications (list j-root j-1970 j-1971)
                                      :predicate-defs preds))
         (wm (engine::build-wm-index snap))
         (jtms (cartulary.jtms:jtms-from-snapshot snap))
         (nogoods (engine:analyze-cluster-contradictions wm jtms)))
    (fiveam:is (= 2 (length nogoods)))
    (let ((sv-ng (find "single-valued-contradiction" nogoods :key (lambda (o) (gethash "kind" o)) :test #'string=))
          (ab-ng (find "absence-contradiction" nogoods :key (lambda (o) (gethash "kind" o)) :test #'string=)))
      (fiveam:is-true sv-ng)
      (fiveam:is-true ab-ng)
      ;; Single-valued culprits trace f-1970 back to its root premise p-root alongside f-1971!
      (fiveam:is (equal (sort (list (fact-id p-root) (fact-id f-1971)) #'string<)
                        (coerce (gethash "culprit_fact_ids" sv-ng) 'list)))
      (fiveam:is (search "retract at least one" (gethash "nogood_summary" sv-ng)))
      (fiveam:is (equal (sort (list (fact-id f-abs) (fact-id f-bus)) #'string<)
                        (coerce (gethash "culprit_fact_ids" ab-ng) 'list))))))
