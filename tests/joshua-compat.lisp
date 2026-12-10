(defpackage #:cartulary.tests.joshua
  (:use #:cl #:cartulary.joshua)
  (:local-nicknames (#:core #:cartulary.core)
                    (#:engine #:cartulary.engine)
                    (#:mem #:cartulary.memory)))

(in-package #:cartulary.tests.joshua)

(enable-joshua-syntax)

(fiveam:def-suite cartulary.tests::joshua-compat :in cartulary.tests::cartulary)
(fiveam:in-suite cartulary.tests::joshua-compat)

(defun make-fresh-joshua-kb ()
  (let ((backend (mem:make-memory-backend)))
    (core:backend-open backend)
    (engine:make-kb :backend backend)))

;;; 1. Insert & Justify (:justification :none -> unknown, then normal tell -> identical canonical EQ!)

(fiveam:test joshua-insert-and-justify
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "joshua-insert")
      (define-predicate edge (from to) (no-variables-in-data-mixin default-predicate-model))
      (let ((truth-events 0))
        (setf (cartulary.joshua::jenv-truth-change-hook (cartulary.joshua::require-joshua-env))
              (lambda (p old new)
                (declare (ignore p old new))
                (incf truth-events)))
        ;; 1. Tell with :justification :none -> indexed unknown, new-entry-p = T
        (multiple-value-bind (p1 new1) (tell [edge a b] :justification :none)
          (fiveam:is (predicationp p1))
          (fiveam:is (eq t new1))
          (fiveam:is (eq *unknown* (predication-truth-value p1)))
          (fiveam:is (= 0 truth-events))
          (let ((found nil))
            (ask [edge a b] (lambda (d) (declare (ignore d)) (setf found t)))
            (fiveam:is (null found)))
          ;; 2. Tell equivalent fact normally -> identical EQ canonical object, old flag NIL, now *TRUE*
          (multiple-value-bind (p2 new2) (tell [edge a b] :justification :premise)
            (fiveam:is (eq p1 p2))
            (fiveam:is (null new2))
            (fiveam:is (eq *true* (predication-truth-value p1)))
            (fiveam:is (= 1 truth-events)))
          ;; 3. Third tell of same truth generates NO additional truth-change event
          (multiple-value-bind (p3 new3) (tell [edge a b] :justification :premise)
            (fiveam:is (eq p1 p3))
            (fiveam:is (null new3))
            (fiveam:is (= 1 truth-events))))))))

;;; 2. Multi-support TELL, selective UNJUSTIFY, and re-TELL restoration preserving canonical fact-id

(fiveam:test joshua-multi-support-unjustify-and-restore
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "joshua-multisupport")
      (define-predicate fact-p (x y) (no-variables-in-data-mixin ltms-predicate-model))
      (let* ((p1 (tell [fact-p alpha beta] :justification :source-1))
             (orig-fid (predication-fact-id p1))
             (p2 (tell [fact-p alpha beta] :justification :source-2)))
        (fiveam:is (eq p1 p2))
        (fiveam:is (string= orig-fid (predication-fact-id p2)))
        (fiveam:is (= 2 (length (all-justifications p1))))
        ;; Withdraw first justification -> STILL *TRUE* via second justification!
        (unjustify p1 :justification :source-1)
        (fiveam:is (eq *true* (predication-truth-value p1)))
        (fiveam:is (= 1 (length (all-justifications p1))))
        ;; Withdraw second justification -> goes *UNKNOWN*, canonical identity preserved!
        (unjustify p1 :justification :source-2)
        (fiveam:is (eq *unknown* (predication-truth-value p1)))
        (fiveam:is (= 0 (length (all-justifications p1))))
        (fiveam:is (null (current-justification p1)))
        ;; Re-tell restores exact same canonical fact-id and *TRUE*!
        (let ((p3 (tell [fact-p alpha beta] :justification :source-1)))
          (fiveam:is (eq p1 p3))
          (fiveam:is (string= orig-fid (predication-fact-id p3)))
          (fiveam:is (eq *true* (predication-truth-value p1)))
          (fiveam:is (= 1 (length (all-justifications p1)))))))))

;;; 3. Variable-bearing stored facts, lookup, nonlocal exit unwind, and no-variables-in-data-mixin

(fiveam:test joshua-lookup-unwind-and-variable-facts
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "joshua-vars")
      (define-predicate rigid (x y) (no-variables-in-data-mixin default-predicate-model))
      (define-predicate same-pair (x y) (default-predicate-model))
      ;; no-variables-in-data-mixin rejects telling a variable-bearing fact
      (fiveam:signals variables-not-allowed-error
        (tell [rigid ?x ?x]))
      ;; Store a variable-bearing fact [same-pair ?x ?x] plus 19 ground alternatives
      (tell [same-pair ?x ?x])
      (dotimes (i 19)
        (let ((sym (intern (format nil "ITEM-~D" i) :cartulary.tests.joshua)))
          (tell (predication-maker (list 'same-pair sym sym)))))
      ;; Conflicting constants do NOT match
      (let ((hits 0))
        (ask [same-pair foo bar] (lambda (d) (declare (ignore d)) (incf hits)))
        (fiveam:is (= 0 hits)))
      ;; Equal constants match (and nonlocal exit leaves stored variable usable for next query!)
      (let ((first-hit
              (block early
                (ask [same-pair alpha alpha]
                     (lambda (d)
                       (return-from early (ask-database-predication d)))))))
        (fiveam:is (predicationp first-hit)))
      ;; Second query with different equal constants still succeeds cleanly!
      (let ((second-hit nil))
        (ask [same-pair gamma gamma]
             (lambda (d)
               (declare (ignore d))
               (setf second-hit t)))
        (fiveam:is (eq t second-hit)))
      ;; Query binding variables across all 19+ ground alternatives with early exit & binding unwind
      (let ((collected '()))
        (block stop-at-5
          (ask [same-pair ?u ?v]
               (lambda (d)
                 (declare (ignore d))
                 (fiveam:is (eq ?u ?v))
                 (push ?u collected)
                 (when (= 5 (length collected))
                   (return-from stop-at-5)))))
        (fiveam:is (= 5 (length collected)))))))

;;; 4. Ask policies (data -> backward rules -> questions), zero values, and early exit

(fiveam:test joshua-ask-policies-and-early-exit
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "joshua-ask-policies")
      (define-predicate base-tag (x y) (default-predicate-model))
      (define-predicate target-tag (x y) (default-predicate-model))
      (defrule derive-target (:backward)
        IF [base-tag ?x ?y]
        THEN [target-tag ?x ?y])
      (tell [target-tag item data-answer])
      (tell [base-tag item backward-answer])
      (let ((question-calls 0))
        (define-question 'target-tag
          (lambda (goal env cont)
            (declare (ignore goal env))
            (incf question-calls)
            (funcall cont (list (cons "?y" 'question-answer)))))
        ;; All 4 combinations of (:do-backward-rules, :do-questions)
        (flet ((run-ask (bw q)
                 (let ((tags '()))
                   (let ((vals (multiple-value-list
                                (ask [target-tag item ?y]
                                     (lambda (d)
                                       (declare (ignore d))
                                       (push ?y tags))
                                     :do-backward-rules bw
                                     :do-questions q))))
                     (fiveam:is (null vals) "Ordinary ASK completion returns zero values"))
                   (nreverse tags))))
          (fiveam:is (equal '(data-answer) (run-ask nil nil)))
          (fiveam:is (equal '(data-answer backward-answer) (run-ask t nil)))
          (fiveam:is (equal '(data-answer question-answer) (run-ask nil t)))
          (fiveam:is (equal '(data-answer backward-answer question-answer) (run-ask t t))))
        ;; Early exit on first (data) answer skips backward rules AND questions!
        (let ((before-q question-calls)
              (first-ans
                (block done
                  (ask [target-tag item ?y]
                       (lambda (d)
                         (declare (ignore d))
                         (return-from done ?y))
                       :do-backward-rules t
                       :do-questions t))))
          (fiveam:is (eq 'data-answer first-ans))
          (fiveam:is (= before-q question-calls)))
        ;; UNTELL pattern retracts matching data facts without calling question handler!
        (let ((before-q question-calls))
          (untell [target-tag item ?y])
          (fiveam:is (= before-q question-calls))
          (let ((remaining '()))
            (ask [target-tag item ?y]
                 (lambda (d) (declare (ignore d)) (push ?y remaining))
                 :do-backward-rules nil :do-questions nil)
            (fiveam:is (null remaining))))))))

;;; 5. Forward importance ordering (high-priority rule retracts low-priority rule's support!)

(fiveam:test joshua-forward-importance-ordering
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "joshua-importance")
      (define-predicate trigger (x) (ltms-predicate-model))
      (let ((log '()))
        (defrule low-prio-rule (:forward :importance 10)
          IF [trigger ?x]
          THEN (push (list :low ?x) log))
        (defrule high-prio-rule (:forward :importance 100)
          IF [trigger ?x]
          THEN (progn
                 (push (list :high ?x) log)
                 (unjustify (predication-maker (list 'trigger ?x)))))
        (tell [trigger alarm])
        ;; High-priority rule (100) ran first and unjustified [trigger alarm],
        ;; so low-priority rule (10) MUST NOT have run!
        (fiveam:is (equal '((:high alarm)) log))))))

;;; 6. LTMS 4-valued truth lattice (*true*, *false*, *unknown*, *contradictory*)

(fiveam:test joshua-ltms-truth-values-and-contradiction
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "joshua-ltms")
      (define-predicate status (x state) (ltms-predicate-model))
      (let ((p (tell [status reactor safe] :justification :sensor-1)))
        (fiveam:is (eq *true* (predication-truth-value p)))
        (tell [status reactor safe] :truth-value *false* :justification :sensor-2)
        (fiveam:is (eq *contradictory* (predication-truth-value p)))
        (fiveam:is (not (null (joshua-contradictions))))))))

;;; 7. Full NetHack Dragon Inference Scenario (from scripts/nethack-dragon-joshua.lisp!)

(defun sort-symbol-pairs (pairs)
  (sort (copy-list pairs)
        (lambda (a b)
          (or (string-lessp (symbol-name (first a)) (symbol-name (first b)))
              (and (string-equal (symbol-name (first a)) (symbol-name (first b)))
                   (string-lessp (symbol-name (second a)) (symbol-name (second b))))))))

(defun nh-canonical-belief (pattern)
  (let ((found nil))
    (ask pattern
         (lambda (derivation)
           (let ((db-pred (ask-database-predication derivation)))
             (when (predicationp db-pred)
               (setf found db-pred))))
         :do-backward-rules nil
         :do-questions nil)
    found))

(defun nh-query-armor-blocks-attack ()
  (let ((acc nil))
    (ask [armor-blocks-attack ?armor ?attack]
         (lambda (d)
           (declare (ignore d))
           (pushnew (list ?armor ?attack) acc :test #'equal)))
    (sort-symbol-pairs acc)))

(defun nh-query-counters-dragon (&optional dragon)
  (let ((acc nil))
    (ask [counters-dragon-breath ?armor ?dragon]
         (lambda (d)
           (declare (ignore d))
           (if dragon
               (when (eq ?dragon dragon)
                 (pushnew ?armor acc :test #'eq))
               (pushnew (list ?armor ?dragon) acc :test #'equal))))
    (if dragon
        (sort acc #'string-lessp :key #'symbol-name)
        (sort-symbol-pairs acc))))

(defun nh-query-universal-dragon-armor (&key (do-backward-rules t))
  (let ((acc nil))
    (ask [universal-dragon-armor ?armor]
         (lambda (d)
           (declare (ignore d))
           (pushnew ?armor acc :test #'eq))
         :do-backward-rules do-backward-rules)
    (sort acc #'string-lessp :key #'symbol-name)))

(defun nh-query-edible-dragon-self-defense ()
  (let ((acc nil))
    (ask [corpse-blocks-own-breath ?dragon ?attack]
         (lambda (d)
           (declare (ignore d))
           (pushnew (list ?dragon ?attack) acc :test #'equal)))
    (sort-symbol-pairs acc)))

(defun nh-belief-holds-p (pattern &key (do-backward-rules t))
  (let ((matched nil))
    (ask pattern
         (lambda (d)
           (declare (ignore d))
           (setf matched t))
         :do-backward-rules do-backward-rules
         :do-questions nil)
    matched))

(defun nh-justification-tree (predication &optional (depth 3))
  (when (and (predicationp predication) (> depth 0))
    (let ((just (current-justification predication)))
      (if (null just)
          (list (predication-statement predication) :unjustified)
          (multiple-value-bind (mnemonic supportee true-sup false-sup unknown-sup)
              (destructure-justification just)
            (declare (ignore supportee))
            (let ((children (append true-sup false-sup unknown-sup)))
              (if (or (null children) (<= depth 1))
                  (list (predication-statement predication) mnemonic)
                  (list (predication-statement predication)
                        mnemonic
                        (mapcar (lambda (child)
                                  (nh-justification-tree child (1- depth)))
                                children)))))))))

(fiveam:test joshua-nethack-dragon-full-scenario
  (let ((kb (make-fresh-joshua-kb)))
    (with-joshua-kb (kb "nethack-dragon")
      ;; 1. Base ontology predicates
      (define-predicate nh-entity (entity kind label)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate blocks-attack (intrinsic attack)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate conveys-intrinsic (monster intrinsic)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate deals-attack (monster attack)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate equips-in-slot (item slot)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate grants-intrinsic (item intrinsic)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate made-of (item material)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate occupied-by (slot item)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate resistant-to (monster intrinsic)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate supertype (entity parent)
        (no-variables-in-data-mixin ltms-predicate-model))

      ;; 2. Derived predicates
      (define-predicate armor-blocks-attack (armor attack)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate counters-dragon-breath (armor dragon)
        (no-variables-in-data-mixin ltms-predicate-model))
      (define-predicate universal-dragon-armor (armor)
        (no-variables-in-data-mixin default-predicate-model))
      (define-predicate corpse-blocks-own-breath (dragon attack)
        (no-variables-in-data-mixin default-predicate-model))

      ;; 3. Forward join rules (compiled to Cartulary :forward declarative rules!)
      (defrule armor-intrinsic-defense (:forward)
        IF [and [grants-intrinsic ?armor ?intrinsic]
                [blocks-attack ?intrinsic ?attack]]
        THEN [armor-blocks-attack ?armor ?attack])

      (defrule suit-counters-dragon (:forward)
        IF [and [equips-in-slot ?armor slot-suit]
                [armor-blocks-attack ?armor ?attack]
                [supertype ?dragon class-dragon]
                [deals-attack ?dragon ?attack]]
        THEN [counters-dragon-breath ?armor ?dragon])

      ;; 4. Backward demand-driven rules (compiled to Cartulary :backward rules!)
      (defrule universal-dragon-suit (:backward)
        IF [and [counters-dragon-breath ?armor red-dragon]
                [counters-dragon-breath ?armor silver-dragon]]
        THEN [universal-dragon-armor ?armor])

      (defrule edible-dragon-self-defense (:backward)
        IF [and [supertype ?dragon class-dragon]
                [deals-attack ?dragon ?attack]
                [conveys-intrinsic ?dragon ?intrinsic]
                [blocks-attack ?intrinsic ?attack]]
        THEN [corpse-blocks-own-breath ?dragon ?attack])

      ;; Verify clear(t, nil) keeps all 4 rules intact
      (clear t nil)
      (fiveam:is (= 4 (getf (list-rules) :total)))

      ;; 5. Assert all 36 premises from scripts/nethack-dragon-joshua.lisp
      (tell [nh-entity attack-cold attack-type "Cold Attack"] :justification :premise)
      (tell [nh-entity attack-fire attack-type "Fire Attack"] :justification :premise)
      (tell [nh-entity class-dragon monster-class "Dragon Class"] :justification :premise)
      (tell [nh-entity cold-resistance intrinsic "Cold Resistance"] :justification :premise)
      (tell [nh-entity fire-resistance intrinsic "Fire Resistance"] :justification :premise)
      (tell [nh-entity mat-dragon-hide material "Dragon Hide (Material)"] :justification :premise)
      (tell [nh-entity red-dragon monster "Red Dragon"] :justification :premise)
      (tell [nh-entity red-dragon-scale-mail item "Red Dragon Scale Mail"] :justification :premise)
      (tell [nh-entity red-dragon-scales item "Red Dragon Scales"] :justification :premise)
      (tell [nh-entity reflection intrinsic "Reflection"] :justification :premise)
      (tell [nh-entity silver-dragon monster "Silver Dragon"] :justification :premise)
      (tell [nh-entity silver-dragon-scales item "Silver Dragon Scales"] :justification :premise)
      (tell [nh-entity slot-suit equipment-slot "Body Armor (Suit) Equipment Slot"] :justification :premise)

      (tell [blocks-attack fire-resistance attack-fire] :justification :premise)
      (tell [blocks-attack cold-resistance attack-cold] :justification :premise)
      (tell [blocks-attack reflection attack-fire] :justification :premise)
      (tell [blocks-attack reflection attack-cold] :justification :premise)
      (tell [supertype red-dragon class-dragon] :justification :premise)
      (tell [deals-attack red-dragon attack-fire] :justification :premise)
      (tell [resistant-to red-dragon fire-resistance] :justification :premise)
      (tell [conveys-intrinsic red-dragon fire-resistance] :justification :premise)
      (tell [supertype silver-dragon class-dragon] :justification :premise)
      (tell [deals-attack silver-dragon attack-cold] :justification :premise)
      (tell [resistant-to silver-dragon cold-resistance] :justification :premise)
      (tell [made-of red-dragon-scale-mail mat-dragon-hide] :justification :premise)
      (tell [grants-intrinsic red-dragon-scale-mail fire-resistance] :justification :premise)
      (tell [made-of silver-dragon-scales mat-dragon-hide] :justification :premise)
      (tell [grants-intrinsic silver-dragon-scales reflection] :justification :premise)
      (tell [made-of red-dragon-scales mat-dragon-hide] :justification :premise)
      (tell [grants-intrinsic red-dragon-scales fire-resistance] :justification :premise)
      (tell [occupied-by slot-suit red-dragon-scale-mail] :justification :premise)
      (tell [occupied-by slot-suit red-dragon-scales] :justification :premise)
      (tell [occupied-by slot-suit silver-dragon-scales] :justification :premise)
      (tell [equips-in-slot red-dragon-scale-mail slot-suit] :justification :premise)
      (tell [equips-in-slot red-dragon-scales slot-suit] :justification :premise)
      (tell [equips-in-slot silver-dragon-scales slot-suit] :justification :premise)

      ;; 6. Verify forward derivations, backward derivations, N-ary query, and negative controls
      (fiveam:is (equal '((red-dragon-scale-mail attack-fire)
                          (red-dragon-scales attack-fire)
                          (silver-dragon-scales attack-cold)
                          (silver-dragon-scales attack-fire))
                        (nh-query-armor-blocks-attack)))
      (fiveam:is (equal '(red-dragon-scale-mail red-dragon-scales silver-dragon-scales)
                        (nh-query-counters-dragon 'red-dragon)))
      (fiveam:is (equal '(silver-dragon-scales)
                        (nh-query-counters-dragon 'silver-dragon)))
      ;; Backward rule universal-dragon-suit: NOT stored in DB, only derived on demand!
      (fiveam:is (null (nh-query-universal-dragon-armor :do-backward-rules nil)))
      (fiveam:is (equal '(silver-dragon-scales)
                        (nh-query-universal-dragon-armor :do-backward-rules t)))
      ;; Backward rule edible-dragon-self-defense
      (fiveam:is (equal '((red-dragon attack-fire))
                        (nh-query-edible-dragon-self-defense)))
      ;; N-ary query over nh-entity
      (let ((items '()))
        (ask [nh-entity ?ent item ?label]
             (lambda (d)
               (declare (ignore d))
               (push (list ?ent ?label) items)))
        (fiveam:is (= 3 (length items)))
        (fiveam:is (member '(silver-dragon-scales "Silver Dragon Scales") items :test #'equal)))
      ;; Negative controls
      (fiveam:is (null (nh-belief-holds-p [armor-blocks-attack red-dragon-scales attack-cold])))
      (fiveam:is (null (nh-belief-holds-p [armor-blocks-attack red-dragon-scale-mail attack-cold])))
      (fiveam:is (null (nh-belief-holds-p [counters-dragon-breath red-dragon-scales silver-dragon])))
      (fiveam:is (null (nh-belief-holds-p [corpse-blocks-own-breath silver-dragon attack-cold])))

      ;; 7. Explain & justification tree for derived [counters-dragon-breath silver-dragon-scales silver-dragon]
      (let* ((silver-belief (nh-canonical-belief [counters-dragon-breath silver-dragon-scales silver-dragon]))
             (proof-tree (nh-justification-tree silver-belief 3))
             (explain-text (with-output-to-string (s) (explain silver-belief 3 s))))
        (fiveam:is (predicationp silver-belief))
        (fiveam:is (eq 'suit-counters-dragon (second proof-tree)))
        (fiveam:is (consp (third proof-tree)))
        (fiveam:is (search "suit-counters-dragon" explain-text)))

      ;; 8. Non-monotonic UNJUSTIFY on [blocks-attack reflection attack-cold]:
      ;; withdraws silver-dragon counter & universal-dragon-armor while keeping red-dragon intact!
      (let* ((refl-cold (nh-canonical-belief [blocks-attack reflection attack-cold]))
             (refl-cold-fid (predication-fact-id refl-cold)))
        (fiveam:is (predicationp refl-cold))
        (unjustify refl-cold)
        (fiveam:is (eq *unknown* (predication-truth-value refl-cold)))
        (fiveam:is (null (nh-query-counters-dragon 'silver-dragon)))
        (fiveam:is (equal '(red-dragon-scale-mail red-dragon-scales silver-dragon-scales)
                          (nh-query-counters-dragon 'red-dragon)))
        (fiveam:is (null (nh-query-universal-dragon-armor :do-backward-rules t)))
        ;; 9. Re-telling [blocks-attack reflection attack-cold] restores canonical fact-id & derivations!
        (let ((restored (tell [blocks-attack reflection attack-cold] :justification :premise)))
          (fiveam:is (eq refl-cold restored))
          (fiveam:is (string= refl-cold-fid (predication-fact-id restored)))
          (fiveam:is (equal '(silver-dragon-scales)
                            (nh-query-counters-dragon 'silver-dragon)))
          (fiveam:is (equal '(silver-dragon-scales)
                            (nh-query-universal-dragon-armor :do-backward-rules t))))))))

(fiveam:test phase1b-joshua-occurs-check-false-ask-and-clear-preservation
  (let* ((backend (cartulary.memory:make-memory-backend))
         (resolver (cartulary.lexical:make-lexical-resolver))
         (kb (progn (core:backend-open backend)
                    (engine:make-kb :backend backend :resolver resolver))))
    ;; 1. Occurs check in unify-terms prevents infinite loop on ?x = (f ?x)
    (multiple-value-bind (subst ok) (cartulary.joshua::unify-terms '?x '(f ?x) '())
      (fiveam:is (null ok))
      (fiveam:is (null subst)))
    (multiple-value-bind (subst ok) (cartulary.joshua::unify-terms '(f ?x) '?x '())
      (fiveam:is (null ok))
      (fiveam:is (null subst)))
    ;; 2. %ask / ask with :truth-value *false* returns ONLY *false* matches, never *true*!
    (with-joshua-kb (kb "p1b-joshua")
      (tell [likes alice bob] :truth-value *true*)
      (tell [likes alice charlie] :truth-value *false*)
      (let ((true-hits '())
            (false-hits '()))
        (ask [likes alice ?who]
             (lambda (d) (declare (ignore d)) (push ?who true-hits))
             :truth-value *true*)
        (ask [likes alice ?who]
             (lambda (d)
               (fiveam:is (eql *false* (ask-truth-value d)))
               (push ?who false-hits))
             :truth-value *false*)
        (fiveam:is (equal '(bob) true-hits))
        (fiveam:is (equal '(charlie) false-hits)))
      ;; Invalid :truth-value signals joshua-error
      (fiveam:is (eq :err
                     (handler-case
                         (ask [likes alice ?who] (lambda (d) (declare (ignore d))) :truth-value :bogus)
                       (joshua-error () :err))))
      ;; 3. clear with clear-database = nil preserves anchors/other snapshot slots while clearing rules
      (let* ((anchor (make-instance 'core:source-anchor :id (core:make-uuid-v7)
                                                        :cluster-id "p1b-joshua"
                                                        :anchor-key "sec:keep"
                                                        :kind :manual-section
                                                        :locator "manual:99"))
             (ver (core:cluster-version (engine:find-cluster kb "p1b-joshua")))
             (cs (core:make-changeset :cluster-id "p1b-joshua" :expected-version ver :agent-id "test")))
        (core:changeset-insert cs anchor)
        (core:commit-changeset backend cs)
        (engine:refresh-cluster-state kb "p1b-joshua")
        (defrule p1b-tmp-rule (:backward)
          IF [likes ?a ?b]
          THEN [knows ?a ?b])
        (clear nil t)
        (let ((snap (core:load-cluster-snapshot backend "p1b-joshua")))
          (fiveam:is (= 1 (length (core:snapshot-anchors snap)))
                     "clear with clear-database=nil must preserve anchors")
          (fiveam:is (null (core:snapshot-rules snap))
                     "clear with undefine-rules=t must clear rules")
          (fiveam:is (plusp (length (core:snapshot-facts snap))))))
      ;; 4. clear with clear-database = t drops stale resolver index via reset-cluster-snapshot
      (clear t t)
      (fiveam:is (null (core:resolve-candidates resolver "p1b-joshua" "alice"))))))

(disable-joshua-syntax)
