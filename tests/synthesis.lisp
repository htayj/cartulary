(in-package #:cartulary.tests)

(fiveam:def-suite synthesis :in cartulary)
(fiveam:in-suite synthesis)

;;; Fixtures: five small source catalogs committed straight to the backend, and one synthesis.

(defparameter *sc* "synth/mux@rev1")

(defun seed-source (backend cluster-id entities facts)
  "ENTITIES: (slug meta-kind &optional stub-p). FACTS: (subject predicate object), where a string
object names an entity of CLUSTER-ID, (:lit value) is a literal, and a keyword is a vocabulary literal."
  (let ((changeset (make-changeset :cluster-id cluster-id :expected-version 0
                                   :cluster-record (make-cluster-instance :layer-kind :source-catalog :id cluster-id
                                                                          :gate-status :ready))))
    (loop for (slug meta-kind stub) in entities
          do (changeset-insert changeset (make-entity :cluster-id cluster-id :slug slug :meta-kind meta-kind
                                                      :canonical-name slug :stub-p stub)))
    (loop for (subject predicate object) in facts
          do (changeset-insert changeset
                               (make-instance 'fact :id (make-uuid-v7) :cluster-id cluster-id
                                                    :subject (make-qid cluster-id subject) :predicate predicate
                                                    :object (cond ((stringp object)
                                                                   (make-entity-object (make-qid cluster-id object)))
                                                                  ((keywordp object) (make-literal-object (vocab-string object)))
                                                                  (t (make-literal-object (second object)))))))
    (commit-changeset backend changeset)))

(defun invariant-facts (slug family &rest applies-to)
  (list* (list slug "invariant-family" family)
         (list slug "statement" (list :lit (format nil "~A holds." slug)))
         (mapcar (lambda (target) (list slug "applies-to" target)) applies-to)))

(defparameter *mux-weights*
  '(("source/clim-2" . 0.34) ("source/gnu-emacs" . 0.33) ("source/stumpwm" . 0.33)
    ("source/common-term") ("source/herdr-core")))

(defun mux-kb (&key (sources '("source/clim-2" "source/gnu-emacs" "source/stumpwm" "source/herdr-core" "source/common-term")))
  (let* ((backend (backend-open (cartulary.memory:make-memory-backend)))
         (kb (engine:make-kb :backend backend)))
    (seed-source backend "source/clim-2"
                 '(("application-frame" :concept) ("command-table" :concept) ("sheet" :concept) ("presentation" :concept)
                   ("inv-command-dispatch" :invariant) ("unfinished" :concept t))
                 (invariant-facts "inv-command-dispatch" :dispatch-order "command-table"))
    (seed-source backend "source/gnu-emacs"
                 '(("frame" :concept) ("live-window" :concept) ("buffer" :concept) ("major-mode" :concept)
                   ("window-configuration" :concept) ("window-shows" :relation)
                   ("inv-shared-buffer" :invariant) ("inv-mode-dispatch" :invariant) ("inv-config-undo" :invariant))
                 (append '(("window-shows" "domain" "live-window") ("window-shows" "range" "buffer")
                           ("window-shows" "cardinality" (:lit "N:1")))
                         (invariant-facts "inv-shared-buffer" :cardinality-sharing "buffer")
                         (invariant-facts "inv-mode-dispatch" :dispatch-order "major-mode")
                         (invariant-facts "inv-config-undo" :lifetime-decoupling "window-configuration")))
    (seed-source backend "source/stumpwm"
                 '(("tile-frame" :concept) ("group" :concept) ("head" :concept) ("frame-preference" :concept)
                   ("inv-exclusive-window" :invariant))
                 (invariant-facts "inv-exclusive-window" :exclusivity "tile-frame"))
    (seed-source backend "source/herdr-core"
                 '(("terminal" :concept) ("inv-single-winsize" :invariant) ("inv-respawn" :invariant))
                 (append (invariant-facts "inv-single-winsize" :geometry-authority "terminal")
                         (invariant-facts "inv-respawn" :lifetime-decoupling "terminal")))
    (seed-source backend "source/common-term"
                 '(("input-encoder" :concept) ("inv-encoder-dispatch" :invariant))
                 (invariant-facts "inv-encoder-dispatch" :dispatch-order "input-encoder"))
    (engine:create-cluster kb :id "synth/mux" :description "common-mux" :layer-kind :synthesis :imports sources
                              :profile (list :name "balanced" :source-weights *mux-weights*) :agent-id "planner")
    kb))

(defun sq (source slug) (make-qid (format nil "source/~A" source) slug))
(defun mq (slug) (make-qid *sc* slug))

(defun target (slug &optional (meta-kind :concept))
  (list :slug slug :meta-kind meta-kind :canonical-name (string-capitalize slug)))

(defun derive (kb operator sources &rest arguments)
  (apply #'engine:apply-derivation kb *sc* :operator operator :source-entities sources
         :rationale (format nil "~(~A~) for the test" operator) :agent-id "planner" arguments))

(defun align (kb left right rel &rest arguments)
  (apply #'engine:record-alignment kb *sc* :left left :right right :alignment-rel rel :agent-id "planner" arguments))

(defun sstate (kb) (engine:ensure-cluster-state kb *sc*))
(defun swm (kb) (engine:state-wm (sstate kb)))
(defun sfindings (kb kind) (engine::findings-of-kind (engine:state-findings (sstate kb)) kind))
(defun sgate (kb) (cluster-gate-status (engine:find-cluster kb *sc*)))

(defun live-facts-of (kb subject predicate)
  (engine::wm-facts-about (swm kb) subject predicate))

(defun synthesis-errors (tool result)
  (instance-errors (result->json result) (gw::tool-output-schema (gw::find-tool tool))))

(defun boundary-violation (thunk)
  (handler-case (progn (funcall thunk) nil)
    (layer-boundary-violation (condition) condition)))

(defmacro signals-field ((field) &body body)
  "Like SIGNALS-VALIDATION, but reports which field failed."
  `(let ((condition (handler-case (progn ,@body nil) (validation-error (condition) condition))))
     (fiveam:is (and condition (equal ,field (validation-error-field condition)))
                "expected a validation error on ~S, got ~S" ,field
                (and condition (list (validation-error-field condition) (princ-to-string condition))))))

;;; Guards

(fiveam:test synthesis-guards-reject-freehand-and-phantoms
  (let ((kb (mux-kb)))
    (let ((freehand (boundary-violation
                     (lambda () (tell kb *sc* (list (list :subject "buffer" :predicate "summary" :object (list :literal "x")))
                                      :source-ref "notes" :agent-id "planner")))))
      (fiveam:is (typep freehand 'freehand-target-noun))
      (fiveam:is (string= "freehand-target-noun" (layer-boundary-violation-rule freehand))))
    (let ((engine:*derivation-context* '(:operator :borrow)))
      (fiveam:is (typep (boundary-violation
                         (lambda () (tell kb *sc* (list (list :subject "buffer" :predicate "derived-from"
                                                              :object (list :entity (sq "gnu-emacs" "major-mode-phantom"))))
                                          :source-ref "notes")))
                        'phantom-import)))
    (dolist (phantom (list (sq "gnu-emacs" "major-mode-phantom") (sq "clim-2" "unfinished") "source/elsewhere#thing"))
      (let ((condition (boundary-violation (lambda () (derive kb :borrow (list phantom) :target (target "x"))))))
        (fiveam:is (typep condition 'phantom-import) "~A should be a phantom import" phantom)
        (fiveam:is (equal phantom (and condition (layer-boundary-violation-offending condition))))))
    (fiveam:is (typep (boundary-violation (lambda () (align kb (sq "clim-2" "unfinished") (sq "gnu-emacs" "frame")
                                                            :partial-analog)))
                      'phantom-import))
    (signals-field ("synth_cluster")
      (engine:apply-derivation kb "source/clim-2" :operator :borrow :source-entities (list (sq "clim-2" "sheet"))
                                                  :rationale "x" :target (target "sheet")))))

;;; Alignments and homonyms

(fiveam:test homonyms-until-aligned
  (let ((kb (mux-kb)))
    (flet ((homonym-pairs ()
             (mapcar (lambda (finding) (finding-subjects finding)) (sfindings kb :unaligned-homonym))))
      (fiveam:is (equal (list (list (sq "clim-2" "application-frame") (sq "gnu-emacs" "frame"))
                              (list (sq "clim-2" "application-frame") (sq "stumpwm" "tile-frame"))
                              (list (sq "gnu-emacs" "frame") (sq "stumpwm" "tile-frame")))
                        (homonym-pairs)))
      (let ((result (align kb (sq "clim-2" "application-frame") (sq "gnu-emacs" "frame") :partial-analog)))
        (fiveam:is (null (synthesis-errors "record_alignment" result)))
        (fiveam:is (= 1 (getf result :cleared-findings)))
        (fiveam:is (= 2 (getf result :remaining-unaligned-homonyms))))
      (let ((result (align kb (sq "stumpwm" "tile-frame") (sq "gnu-emacs" "frame") "false-friend"
                           :notes "a tile slot, not an OS window")))
        (fiveam:is (= 1 (getf result :remaining-unaligned-homonyms))))
      (align kb (sq "stumpwm" "tile-frame") (sq "gnu-emacs" "live-window") :partial-analog
             :distinguishing-invariants (list (sq "gnu-emacs" "inv-shared-buffer") (sq "stumpwm" "inv-exclusive-window")))
      (fiveam:is (= 1 (length (homonym-pairs))) "aligning a non-homonym pair clears nothing")
      (align kb (sq "stumpwm" "tile-frame") (sq "clim-2" "application-frame") :false-friend)
      (fiveam:is (null (homonym-pairs))))
    (let ((alignment (first (engine::wm-alignments-between (swm kb) (sq "gnu-emacs" "live-window") (sq "stumpwm" "tile-frame")))))
      (fiveam:is (equal (list (sq "gnu-emacs" "inv-shared-buffer") (sq "stumpwm" "inv-exclusive-window"))
                        (alignment-distinguishing-invariant-qids alignment)))
      (fiveam:is (string= "planner" (alignment-asserted-by alignment))))
    (signals-field ("right") (align kb (sq "gnu-emacs" "frame") (sq "clim-2" "application-frame") :equivalent-role))
    (signals-field ("right") (align kb (sq "gnu-emacs" "frame") (sq "gnu-emacs" "live-window") :partial-analog))
    (signals-field ("distinguishing_invariants") (align kb (sq "gnu-emacs" "buffer") (sq "clim-2" "presentation") :partial-analog
                                  :distinguishing-invariants (list (sq "gnu-emacs" "major-mode"))))
    (signals-field ("alignment_rel") (align kb (sq "gnu-emacs" "buffer") (sq "clim-2" "presentation") :cousin))))

;;; The nine operators

(fiveam:test constructive-operators
  (let ((kb (mux-kb)))
    (signals-field ("target") (derive kb :borrow (list (sq "gnu-emacs" "buffer"))))
    (let ((borrow (derive kb :borrow (list (sq "gnu-emacs" "buffer")) :target (target "buffer"))))
      (fiveam:is (null (synthesis-errors "apply_derivation" borrow)) "~S" (synthesis-errors "apply_derivation" borrow))
      (fiveam:is (equal (list (mq "buffer")) (getf borrow :derived-entity-ids)))
      (fiveam:is (eq :concept (entity-meta-kind (engine::wm-entity (swm kb) (mq "buffer")))))
      (fiveam:is (= 1 (length (live-facts-of kb (mq "buffer") "derived-from"))))
      (fiveam:is (equal (list (sq "gnu-emacs" "inv-shared-buffer"))
                        (mapcar (lambda (fact) (object-qid (fact-object fact))) (live-facts-of kb (mq "buffer") "inherits-invariant"))))
      (let ((derivation (engine::wm-derivation (swm kb) (getf borrow :derivation-id))))
        (fiveam:is (eq :borrow (derivation-operator derivation)))
        (fiveam:is (string= (getf borrow :lineage-id) (derivation-lineage-id derivation)))
        (fiveam:is (string= (synthesis-profile-id (engine::wm-active-profile (swm kb))) (derivation-profile-id derivation)))
        (fiveam:is (eq :derivation (justification-support
                                    (first (gethash (fact-id (first (live-facts-of kb (mq "buffer") "derived-from")))
                                                    (engine::wm-justifications-by-fact (swm kb)))))))))
    (signals-field ("target") (derive kb :borrow (list (sq "gnu-emacs" "live-window")) :target (target "buffer")))
    (signals-field ("dropped_invariants or added_invariants")
      (derive kb :adapt (list (sq "gnu-emacs" "major-mode")) :target (target "mode")))
    (signals-field ("dropped_invariants")
      (derive kb :adapt (list (sq "gnu-emacs" "major-mode")) :target (target "mode")
                        :dropped-invariants (list (sq "gnu-emacs" "inv-shared-buffer"))))
    (let ((adapt (derive kb :adapt (list (sq "gnu-emacs" "major-mode")) :target (target "mode")
                            :dropped-invariants (list (sq "gnu-emacs" "inv-mode-dispatch"))
                            :added-invariants (list (list :slug "inv-typed-mode" :statement "Modes are typed protocols."
                                                          :invariant-family "dispatch-order" :applies-to '("mode"))))))
      (fiveam:is (equal (list (mq "inv-typed-mode") (mq "mode")) (getf adapt :derived-entity-ids)))
      (fiveam:is (null (live-facts-of kb (mq "mode") "inherits-invariant")) "a dropped invariant is not inherited")
      (fiveam:is (eq :invariant (entity-meta-kind (engine::wm-entity (swm kb) (mq "inv-typed-mode")))))
      (fiveam:is (= 1 (length (live-facts-of kb (mq "inv-typed-mode") "applies-to")))))
    (signals-field ("targets") (derive kb :split (list (sq "stumpwm" "tile-frame")) :targets (list (target "slot"))))
    (let ((split (derive kb :split (list (sq "stumpwm" "tile-frame")) :targets (list (target "slot") (target "layout-leaf")))))
      (fiveam:is (equal (list (mq "layout-leaf") (mq "slot")) (getf split :derived-entity-ids)))
      (fiveam:is (live-facts-of kb (mq "slot") "inherits-invariant")))
    (signals-field ("source_entities (at least two)")
      (derive kb :merge (list (sq "clim-2" "command-table")) :target (target "command-table")
                        :added-invariants (list (list :slug "inv-order" :statement "x" :invariant-family :dispatch-order
                                                      :applies-to '("command-table")
                                                      :resolves (list (sq "clim-2" "inv-command-dispatch")
                                                                      (sq "common-term" "inv-encoder-dispatch"))))))
    (signals-field ("added_invariants with resolves")
      (derive kb :merge (list (sq "clim-2" "command-table") (sq "common-term" "input-encoder")) :target (target "command-table")
                        :added-invariants (list (list :slug "inv-order" :statement "x" :invariant-family :dispatch-order
                                                      :applies-to '("command-table")))))
    (signals-field ("added_invariants.resolves")
      (derive kb :merge (list (sq "clim-2" "command-table") (sq "common-term" "input-encoder")) :target (target "command-table")
                        :added-invariants (list (list :slug "inv-order" :statement "x" :invariant-family :dispatch-order
                                                      :applies-to '("command-table")
                                                      :resolves (list (sq "clim-2" "inv-command-dispatch")
                                                                      (sq "clim-2" "sheet"))))))
    (let ((merge (derive kb :merge (list (sq "clim-2" "command-table") (sq "common-term" "input-encoder"))
                         :target (target "command-table")
                         :added-invariants (list (list :slug "inv-order" :statement "Encoder, then table."
                                                       :invariant-family :dispatch-order :applies-to '("command-table")
                                                       :resolves (list (sq "clim-2" "inv-command-dispatch")
                                                                       (sq "common-term" "inv-encoder-dispatch")))))))
      (fiveam:is (equal (list (mq "command-table") (mq "inv-order")) (getf merge :derived-entity-ids)))
      (fiveam:is (= 2 (length (live-facts-of kb (mq "command-table") "derived-from"))))
      (fiveam:is (= 2 (length (live-facts-of kb (mq "inv-order") "resolves")))))
    (let ((rename (derive kb :rename (list (sq "gnu-emacs" "frame")) :target (target "mux-frame"))))
      (fiveam:is (equal (list (mq "mux-frame")) (getf rename :derived-entity-ids))))
    (derive kb :borrow (list (sq "herdr-core" "terminal")) :target (target "terminal"))
    (signals-field ("connects") (derive kb :bridge-new (list (sq "herdr-core" "terminal")) :target (target "control-lease")
                                                       :connects (list (mq "buffer"))))
    (signals-field ("connects") (derive kb :bridge-new (list (sq "herdr-core" "terminal")) :target (target "control-lease")
                                                       :connects (list (mq "buffer") (mq "nowhere"))))
    (let ((bridge (derive kb :bridge-new (list (sq "herdr-core" "terminal")) :target (target "control-lease")
                          :connects (list (mq "buffer") (mq "terminal")))))
      (fiveam:is (equal (list (mq "control-lease")) (getf bridge :derived-entity-ids)))
      (fiveam:is (= 2 (length (live-facts-of kb (mq "control-lease") "connects")))))))

(fiveam:test disposition-operators
  (let ((kb (mux-kb)))
    (derive kb :borrow (list (sq "gnu-emacs" "live-window")) :target (target "window"))
    (signals-field ("by") (derive kb :subsumed (list (sq "stumpwm" "frame-preference"))))
    (signals-field ("by") (derive kb :subsumed (list (sq "stumpwm" "frame-preference")) :by (list (mq "nowhere"))))
    (let ((subsumed (derive kb :subsumed (list (sq "stumpwm" "frame-preference")) :by (list (mq "window")))))
      (fiveam:is (null (getf subsumed :derived-entity-ids)))
      (fiveam:is (null (synthesis-errors "apply_derivation" subsumed)))
      (fiveam:is (equal (list (mq "window"))
                        (mapcar (lambda (fact) (object-qid (fact-object fact)))
                                (live-facts-of kb (sq "stumpwm" "frame-preference") "subsumed-by")))))
    (signals-field ("until") (derive kb :defer (list (sq "stumpwm" "head"))))
    (derive kb :defer (list (sq "stumpwm" "head")) :until "multi-monitor")
    (fiveam:is (equal '("multi-monitor")
                      (mapcar (lambda (fact) (object-literal-value (fact-object fact)))
                              (live-facts-of kb (sq "stumpwm" "head") "deferred-until"))))
    (signals-field ("reason") (derive kb :drop (list (sq "stumpwm" "group"))))
    (signals-field ("reason") (derive kb :drop (list (sq "stumpwm" "group")) :reason "boring"))
    (signals-field ("target") (derive kb :drop (list (sq "stumpwm" "group")) :reason :wrong-paradigm :target (target "group")))
    (let ((drop (derive kb :drop (list (sq "stumpwm" "group")) :reason "wrong-paradigm")))
      (fiveam:is (eq :drop (derivation-operator (engine::wm-derivation (swm kb) (getf drop :derivation-id)))))
      (fiveam:is (eq :wrong-paradigm (derivation-drop-reason (engine::wm-derivation (swm kb) (getf drop :derivation-id))))))
    (signals-field ("rationale")
      (engine:apply-derivation kb *sc* :operator :defer :source-entities (list (sq "clim-2" "sheet")) :until "v1" :rationale " "))
    (signals-field ("operator")
      (engine:apply-derivation kb *sc* :operator "adopt" :source-entities (list (sq "clim-2" "sheet")) :rationale "x"))))

(fiveam:test superseding-cascades-derived-facts-out
  (let* ((kb (mux-kb))
         (borrow (derive kb :borrow (list (sq "stumpwm" "tile-frame")) :target (target "tile")))
         (old (engine::wm-derivation (swm kb) (getf borrow :derivation-id)))
         (premise (derivation-jtms-fact-id old))
         (derived (append (live-facts-of kb (mq "tile") "derived-from") (live-facts-of kb (mq "tile") "inherits-invariant"))))
    (fiveam:is (= 2 (length derived)))
    (let ((drop (derive kb :drop (list (sq "stumpwm" "tile-frame")) :reason :wrong-paradigm
                                 :supersedes (getf borrow :derivation-id))))
      (fiveam:is (string= (getf borrow :lineage-id) (getf drop :lineage-id)) "supersedes keeps the lineage")
      (let ((wm (swm kb)))
        (fiveam:is (eq :superseded (derivation-status (engine::wm-derivation wm (derivation-id old)))))
        (fiveam:is (string= (derivation-id old)
                            (derivation-supersedes-id (engine::wm-derivation wm (getf drop :derivation-id)))))
        (fiveam:is (equal (list (derivation-id old) (getf drop :derivation-id))
                          (sort (mapcar #'derivation-id (engine::wm-lineage wm (getf borrow :lineage-id))) #'string<)))
        (dolist (fact (cons (engine::wm-fact wm premise) derived))
          (let ((now (engine::wm-fact wm (fact-id fact))))
            (fiveam:is (eq :retracted (fact-status now)))
            (fiveam:is (string= premise (fact-retraction-cause now)) "cascaded from the derivation premise")))
        (fiveam:is (null (live-facts-of kb (mq "tile") "inherits-invariant")))))
    (fiveam:is (= 2 (getf (ask kb *sc* (list :subject (mq "tile")) :include-retracted t) :total)))
    (signals-field ("supersedes")
      (derive kb :defer (list (sq "stumpwm" "tile-frame")) :until "v2" :supersedes (getf borrow :derivation-id)))
    (let ((again (derive kb :borrow (list (sq "stumpwm" "tile-frame")) :target (target "tile"))))
      (fiveam:is (string/= (getf borrow :lineage-id) (getf again :lineage-id)))
      (fiveam:is (= 1 (length (live-facts-of kb (mq "tile") "derived-from")))
                 "a superseded target can be derived again"))))

;;; Conservation

(fiveam:test every-source-entity-is-disposed-of
  (let ((kb (mux-kb :sources '("source/gnu-emacs" "source/herdr-core"))))
    (flet ((unaccounted () (mapcar (lambda (finding) (first (finding-subjects finding)))
                                   (sfindings kb :unaccounted-source-entity))))
      (fiveam:is (= 12 (length (unaccounted))))
      (let ((counts (getf (derive kb :borrow (list (sq "gnu-emacs" "live-window")) :target (target "window"))
                          :unaccounted-by-source-counts)))
        (fiveam:is (= 7 (gethash "source/gnu-emacs" counts)) "window-shows rides along with its domain")
        (fiveam:is (= 3 (gethash "source/herdr-core" counts))))
      (derive kb :borrow (list (sq "gnu-emacs" "buffer")) :target (target "buffer"))
      (fiveam:is (not (member (sq "gnu-emacs" "inv-shared-buffer") (unaccounted) :test #'string=))
                 "an inherited invariant is accounted for")
      (derive kb :adapt (list (sq "gnu-emacs" "major-mode")) :target (target "mode")
                        :dropped-invariants (list (sq "gnu-emacs" "inv-mode-dispatch")))
      (fiveam:is (not (member (sq "gnu-emacs" "inv-mode-dispatch") (unaccounted) :test #'string=))
                 "an explicitly dropped invariant is accounted for")
      (derive kb :subsumed (list (sq "gnu-emacs" "frame")) :by (list (mq "window")))
      (derive kb :defer (list (sq "gnu-emacs" "window-configuration")) :until "v1")
      (fiveam:is (equal (list (sq "gnu-emacs" "inv-config-undo") (sq "herdr-core" "inv-respawn")
                              (sq "herdr-core" "inv-single-winsize") (sq "herdr-core" "terminal"))
                        (unaccounted))
                 "a deferred concept does not carry its invariants")
      (derive kb :drop (list (sq "gnu-emacs" "inv-config-undo")) :reason :out-of-product-scope)
      (derive kb :adapt (list (sq "herdr-core" "terminal")) :target (target "terminal")
                        :dropped-invariants (list (sq "herdr-core" "inv-single-winsize")))
      (fiveam:is (null (unaccounted)))
      (fiveam:is (eq :ready (sgate kb))))))

;;; Invariant conflicts

(defun conflict-families (kb)
  (mapcar (lambda (finding) (gethash "family" (finding-detail finding))) (sfindings kb :invariant-conflict)))

(fiveam:test sharing-versus-geometry-authority
  (let ((kb (mux-kb)))
    (derive kb :borrow (list (sq "gnu-emacs" "buffer")) :target (target "buffer"))
    (fiveam:is (null (conflict-families kb)))
    (let ((borrow (derive kb :borrow (list (sq "herdr-core" "terminal")) :target (target "terminal"))))
      (fiveam:is (equal '("cardinality-sharing")
                        (mapcar (lambda (finding) (gethash "family" (finding-detail finding)))
                                (getf borrow :active-invariant-conflicts))))
      (fiveam:is (equal (list (sq "gnu-emacs" "inv-shared-buffer") (sq "herdr-core" "inv-single-winsize"))
                        (finding-subjects (first (getf borrow :active-invariant-conflicts))))))
    (derive kb :bridge-new (list (sq "herdr-core" "terminal")) :target (target "control-lease")
                           :connects (list (mq "buffer") (mq "terminal"))
                           :added-invariants (list (list :slug "inv-controller-lease" :invariant-family :geometry-authority
                                                         :statement "One controller sets (rows, cols); observers adapt."
                                                         :applies-to '("control-lease")
                                                         :resolves (list (sq "gnu-emacs" "inv-shared-buffer")
                                                                         (sq "herdr-core" "inv-single-winsize")))))
    (fiveam:is (null (conflict-families kb)) "the resolves axiom covers the pair")))

(fiveam:test dispatch-order-collision-cleared-by-merge
  (let ((kb (mux-kb)))
    (let ((table (derive kb :borrow (list (sq "clim-2" "command-table")) :target (target "command-table"))))
      (derive kb :borrow (list (sq "gnu-emacs" "major-mode")) :target (target "major-mode"))
      (fiveam:is (equal '("dispatch-order") (conflict-families kb)))
      (derive kb :borrow (list (sq "common-term" "input-encoder")) :target (target "input-encoder"))
      (fiveam:is (equal '("dispatch-order" "dispatch-order" "dispatch-order") (conflict-families kb))
                 "three sources, three pairs")
      (fiveam:is (not (eq :ready (sgate kb))))
      (derive kb :merge (list (sq "clim-2" "command-table") (sq "gnu-emacs" "major-mode"))
                        :target (target "command-table") :supersedes (getf table :derivation-id)
                        :added-invariants (list (list :slug "inv-dispatch-precedence" :invariant-family :dispatch-order
                                                      :statement "Literal prefix bypass, then encoder, then mode, then table."
                                                      :applies-to '("command-table")
                                                      :resolves (list (sq "clim-2" "inv-command-dispatch")
                                                                      (sq "gnu-emacs" "inv-mode-dispatch")
                                                                      (sq "common-term" "inv-encoder-dispatch")))))
      (fiveam:is (null (conflict-families kb))))))

(fiveam:test lifetime-decoupling-collision
  (let ((kb (mux-kb)))
    (derive kb :borrow (list (sq "gnu-emacs" "window-configuration")) :target (target "layout-undo"))
    (let ((terminal (derive kb :borrow (list (sq "herdr-core" "terminal")) :target (target "terminal"))))
      (fiveam:is (member "lifetime-decoupling" (conflict-families kb) :test #'string=))
      (derive kb :adapt (list (sq "herdr-core" "terminal")) :target (target "terminal")
                        :supersedes (getf terminal :derivation-id)
                        :dropped-invariants (list (sq "herdr-core" "inv-single-winsize"))
                        :added-invariants (list (list :slug "inv-respawn-restores-layout" :invariant-family :lifetime-decoupling
                                                      :statement "Undoing a layout re-attaches the respawned incarnation."
                                                      :applies-to '("terminal")
                                                      :resolves (list (sq "gnu-emacs" "inv-config-undo")
                                                                      (sq "herdr-core" "inv-respawn"))))))
    (fiveam:is (null (conflict-families kb)))
    (derive kb :borrow (list (sq "gnu-emacs" "buffer")) :target (target "buffer"))
    (fiveam:is (null (conflict-families kb)) "the dropped single-winsize invariant no longer collides with sharing")))

;;; Preference weights

(defun switch-profile (kb weights &key stale)
  "Install WEIGHTS as the active profile (what reweight does in W4.3), optionally marking derivations stale."
  (let* ((state (sstate kb))
         (old (engine::wm-active-profile (engine:state-wm state)))
         (changeset (make-changeset :cluster-id *sc* :expected-version (engine:state-version state))))
    (changeset-update changeset :profile-active :profile-id (synthesis-profile-id old) :active nil)
    (changeset-insert changeset (make-instance 'synthesis-profile :id (make-uuid-v7) :synth-cluster-id *sc*
                                                                  :profile-name "clim-emacs-lean" :source-weights weights
                                                                  :active-p t :created-at (now-timestamp)))
    (dolist (id stale)
      (changeset-update changeset :derivation-status :derivation-id id :status :stale-needs-review))
    (engine:commit-to-state kb state changeset)))

(defparameter *lean-weights*
  '(("source/clim-2" . 0.45) ("source/gnu-emacs" . 0.45) ("source/stumpwm" . 0.10)
    ("source/common-term") ("source/herdr-core")))

(fiveam:test weight-inversion-and-promotion
  (let ((kb (mux-kb)))
    (align kb (sq "stumpwm" "tile-frame") (sq "gnu-emacs" "live-window") :partial-analog)
    (align kb (sq "clim-2" "sheet") (sq "stumpwm" "head") :partial-analog)
    (align kb (sq "herdr-core" "terminal") (sq "gnu-emacs" "buffer") :partial-analog)
    (let ((tile (derive kb :borrow (list (sq "stumpwm" "tile-frame")) :target (target "tile"))))
      (derive kb :defer (list (sq "clim-2" "sheet")) :until "v1")
      (derive kb :borrow (list (sq "herdr-core" "terminal")) :target (target "terminal"))
      (fiveam:is (null (sfindings kb :re-derivation-prompt)) "no prompts while every derivation is on the active profile")
      (switch-profile kb *lean-weights*)
      (let ((wm (swm kb)))
        (fiveam:is (equal (list (list (getf tile :derivation-id) (list (sq "gnu-emacs" "live-window"))))
                          (mapcar (lambda (item) (list (gethash "derivation_id" item)
                                                       (coerce (gethash "preferred_counterparts" item) 'list)))
                                  (engine:stale-derivations-to-review wm)))
                   "the unweighted herdr-core borrow is ignored")
        (fiveam:is (equal (list (list (sq "clim-2" "sheet") "defer" (sq "stumpwm" "head") "partial-analog"))
                          (mapcar (lambda (item) (list (gethash "source_entity" item) (gethash "current_operator" item)
                                                       (gethash "aligned_with" item) (gethash "alignment_rel" item)))
                                  (engine:high-weight-candidates-to-promote wm)))))
      (fiveam:is (equal '("demote" "promote")
                        (sort (mapcar (lambda (finding) (gethash "prompt" (finding-detail finding)))
                                      (sfindings kb :re-derivation-prompt))
                              #'string<)))
      (fiveam:is (every (lambda (finding) (eq :advisory (finding-severity finding))) (sfindings kb :re-derivation-prompt)))
      (derive kb :subsumed (list (sq "stumpwm" "tile-frame")) :by (list (mq "terminal"))
                           :supersedes (getf tile :derivation-id))
      (fiveam:is (equal '("promote") (mapcar (lambda (finding) (gethash "prompt" (finding-detail finding)))
                                             (sfindings kb :re-derivation-prompt)))
                 "re-deriving under the active profile stops the prompt"))))

;;; The synthesis gate

(fiveam:test synthesis-gate-recomputes-on-every-write
  (let ((kb (mux-kb :sources '("source/herdr-core" "source/common-term"))))
    (fiveam:is (eq :draft (sgate kb)))
    (derive kb :borrow (list (sq "herdr-core" "terminal")) :target (target "terminal"))
    (fiveam:is (eq :draft (sgate kb)))
    (let ((last (derive kb :drop (list (sq "common-term" "input-encoder") (sq "common-term" "inv-encoder-dispatch"))
                        :reason :host-delegated)))
      (fiveam:is (eq :ready (getf last :gate-status)))
      (fiveam:is (eq :ready (sgate kb)))
      (fiveam:is (equalp '(("source/common-term" . 0) ("source/herdr-core" . 0))
                         (sort (alexandria:hash-table-alist (getf last :unaccounted-by-source-counts)) #'string< :key #'car)))
      (let ((event (car (last (getf (engine:get-review-feed kb :cluster *sc*) :events)))))
        (fiveam:is (eq :gate-changed (event-kind event)))
        (fiveam:is (string= "ready" (gethash "to" (event-payload event)))))
      (let ((state (switch-profile kb *mux-weights* :stale (list (getf last :derivation-id)))))
        (fiveam:is (= 1 (length (engine::findings-of-kind (engine:state-findings state) :stale-derivation))))
        (engine:recompute-synthesis-gate kb state))
      (fiveam:is (eq :draft (sgate kb)) "a stale derivation blocks the gate")
      (derive kb :drop (list (sq "common-term" "input-encoder") (sq "common-term" "inv-encoder-dispatch"))
                       :reason :host-delegated :supersedes (getf last :derivation-id))
      (fiveam:is (eq :ready (sgate kb)) "reviewing the stale derivation reopens it"))))
