(in-package #:cartulary.joshua)

;;; Protocol of Inference: truth inspection, TELL, UNJUSTIFY, ASK, UNTELL,
;;; EXPLAIN, justifications, CLEAR, and LTMS clause helpers.

;;; Predication truth value inspection

(defun predication-truth-value (pred-or-id)
  "Return current truth value (*TRUE*, *FALSE*, *UNKNOWN*, *CONTRADICTORY*) of PRED-OR-ID."
  (let ((env (when (and *current-kb* (current-cluster-id)) (require-joshua-env))))
    (when (null env)
      (return-from predication-truth-value
        (if (predicationp pred-or-id) (%predication-truth-value pred-or-id) *unknown*)))
    (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
      (let* ((wm (engine:state-wm state))
             (pred (if (predicationp pred-or-id)
                       (or (gethash (statement-canonical-key (predication-statement pred-or-id))
                                    (jenv-canonical-by-key env))
                           pred-or-id)
                       (gethash pred-or-id (jenv-canonical-by-fid env))))
             (fid (cond ((stringp pred-or-id) pred-or-id)
                        (pred (predication-fact-id pred))
                        (t nil)))
             (ltms-key (when pred (format nil "~S" (statement-canonical-key (predication-statement pred)))))
             (ltms-tv (when ltms-key (ltms:node-truth (jenv-ltms env) ltms-key))))
        ;; Check LTMS contradiction / explicit false first
        (when (eq ltms-tv :contradictory)
          (return-from predication-truth-value *contradictory*))
        (when (and ltms-key (gethash ltms-key (jenv-ltms-false-keys env)))
          (let ((fact-live (and fid (let ((f (engine:wm-fact wm fid))) (and f (engine:live-fact-p f))))))
            (return-from predication-truth-value (if fact-live *contradictory* *false*))))
        (when (eq ltms-tv :false)
          (return-from predication-truth-value *false*))
        ;; Check live Cartulary fact (persisted or forward-derived)
        (when fid
          (let ((fact (engine:wm-fact wm fid)))
            (when (and fact (engine:live-fact-p fact))
              (return-from predication-truth-value *true*))))
        ;; Also check by matching triple in WM (for forward-derived facts whose canonical wasn't looked up yet)
        (when (and pred (not (predication-has-variables-p pred)))
          (multiple-value-bind (subj pslug obj) (ground-statement->triple env (predication-statement pred))
            (let* ((okey (engine:object-ref-key obj))
                   (match (find okey (engine:wm-facts-about wm subj pslug)
                                :key #'engine:fact-object-key :test #'string=)))
              (when match
                (setf (predication-fact-id pred) (core:fact-id match)
                      (gethash (core:fact-id match) (jenv-canonical-by-fid env)) pred)
                (return-from predication-truth-value *true*)))))
        *unknown*))))

;;; TELL (with :justification :none, multi-support, LTMS, and forward drain)

(defun format-justification-source-ref (justification source-ref)
  (cond ((and (stringp source-ref) (plusp (length (string-trim " " source-ref))))
         source-ref)
        ((stringp justification) justification)
        ((symbolp justification) (format nil "joshua:~(~A~)" justification))
        (t (format nil "joshua:~S" justification))))

(defun tell (predication &key (justification :premise) source-ref (truth-value *true*) agent-id)
  "Assert PREDICATION into the active Cartulary cluster.
Returns (values canonical-predication new-entry-p) per Joshua 237.3 contract.
Supports :JUSTIFICATION :NONE (index as unknown), multi-support TELL, and LTMS *FALSE*."
  (let* ((env (require-joshua-env))
         (pred (predication-maker predication))
         (stmt (predication-statement pred))
         (psym (first stmt))
         (model (find-predicate-model env psym)))
    (when (and model (joshua-predicate-model-no-variables-p model) (predication-has-variables-p pred))
      (error 'variables-not-allowed-error
             :predication pred
             :message (format nil "Predicate ~S uses NO-VARIABLES-IN-DATA-MIXIN; cannot tell ~S." psym stmt)))
    ;; Register symbols in statement for exact EQ round-trip
    (note-pred-symbol env psym)
    (dolist (a (rest stmt)) (note-entity-symbol env a))
    (multiple-value-bind (canon new-p) (ensure-canonical-predication env pred)
      ;; Case 1: :justification :none -> indexed unknown, do NOT justify in Cartulary yet
      (when (eq justification :none)
        (return-from tell (values canon new-p)))
      (let* ((skey (format nil "~S" (statement-canonical-key stmt)))
             (was-true (eq (predication-truth-value canon) *true*))
             (kb (jenv-kb env))
             (cid (jenv-cluster-id env))
             (sref (format-justification-source-ref justification source-ref)))
        ;; Case 2: LTMS explicit *false* assertion
        (when (eq truth-value *false*)
          (setf (gethash skey (jenv-ltms-false-keys env)) t)
          (ltms:assert-false (jenv-ltms env) skey :mnemonic sref)
          (multiple-value-bind (contradictions nogoods) (ltms:propagate (jenv-ltms env))
            (declare (ignore nogoods))
            (setf (%predication-truth-value canon)
                  (if contradictions *contradictory* *false*)))
          (return-from tell (values canon new-p)))
        ;; Case 3: Ground or variable-bearing positive assertion -> Cartulary TELL!
        (let ((fact-id
                (if (predication-has-variables-p canon)
                    (let* ((pslug (note-pred-symbol env psym))
                           (payload (core:json-object "_joshua_var_stmt"
                                                      (map 'vector (lambda (a) (encode-json-arg env a)) (rest stmt))))
                           (subj (or (and (predication-fact-id canon)
                                          (engine:with-read-state (state kb cid)
                                            (let ((f (engine:wm-fact (engine:state-wm state)
                                                                     (predication-fact-id canon))))
                                              (and f (core:fact-subject f)))))
                                     (core:make-qid cid (format nil "var-fact-~A" (core:make-uuid-v7)))))
                           (res (core:tell kb cid
                                           (list (list :subject subj
                                                       :predicate pslug
                                                       :object (core:make-literal-object payload :json)))
                                           :source-ref sref
                                           :agent-id (or agent-id "joshua"))))
                      (pushnew canon (gethash pslug (jenv-var-facts-by-pred env)) :test #'eq)
                      (first (getf res :fact-ids)))
                    (multiple-value-bind (subj pslug obj) (ground-statement->triple env stmt)
                      (let ((res (core:tell kb cid
                                            (list (list :subject subj :predicate pslug :object obj))
                                            :source-ref sref
                                            :agent-id (or agent-id "joshua"))))
                        (first (getf res :fact-ids)))))))
          (setf (predication-fact-id canon) fact-id
                (gethash fact-id (jenv-canonical-by-fid env)) canon
                (%predication-truth-value canon) *true*)
          ;; Sync LTMS if node was previously tracked in LTMS (e.g. contradiction check)
          (when (or (and model (eq (joshua-predicate-model-tms model) :ltms))
                    (ltms:find-ltms-node (jenv-ltms env) skey))
            (ltms:assert-true (jenv-ltms env) skey :mnemonic sref)
            (multiple-value-bind (contradictions nogoods) (ltms:propagate (jenv-ltms env))
              (declare (ignore nogoods))
              (when (eq (ltms:node-truth (jenv-ltms env) skey) :contradictory)
                (setf (%predication-truth-value canon) *contradictory*))
              (when (and contradictions (gethash skey (jenv-ltms-false-keys env)))
                (setf (%predication-truth-value canon) *contradictory*))))
          ;; Notify truth-change hook on transition from unknown -> true
          (when (and (not was-true) (jenv-truth-change-hook env))
            (funcall (jenv-truth-change-hook env) canon *unknown* *true*))
          ;; Drain procedural forward rules (declarative forward rules already materialized in build-cluster-state!)
          (when (and *forward-drain-hook* (not (jenv-in-drain-p env)))
            (funcall *forward-drain-hook* env))
          (values canon new-p))))))

;;; UNJUSTIFY (selective justification withdrawal via Cartulary UNJUSTIFY)

(defun resolve-fact-id (env pred-or-id)
  (cond ((stringp pred-or-id) pred-or-id)
        ((predicationp pred-or-id)
         (let ((canon (or (gethash (statement-canonical-key (predication-statement pred-or-id))
                                   (jenv-canonical-by-key env))
                          pred-or-id)))
           (or (predication-fact-id canon)
               (when (not (predication-has-variables-p canon))
                 (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
                   (let ((wm (engine:state-wm state)))
                     (multiple-value-bind (subj pslug obj) (ground-statement->triple env (predication-statement canon))
                       (let ((match (find (engine:object-ref-key obj)
                                          (engine:wm-facts-about wm subj pslug)
                                          :key #'engine:fact-object-key :test #'string=)))
                         (when match
                           (setf (predication-fact-id canon) (core:fact-id match)
                                 (gethash (core:fact-id match) (jenv-canonical-by-fid env)) canon)
                           (core:fact-id match))))))))))
        ((consp pred-or-id)
         (resolve-fact-id env (predication-maker pred-or-id)))
        (t nil)))

(defun justification-matches-spec-p (just spec)
  (cond ((null spec) t)
        ((typep spec 'core:justification) (string= (core:justification-id just) (core:justification-id spec)))
        ((stringp spec)
         (or (string= (core:justification-id just) spec)
             (let ((d (core:justification-detail just)))
               (and (hash-table-p d) (equal (gethash "source_ref" d) spec)))))
        ((symbolp spec)
         (let ((expected (format nil "joshua:~(~A~)" spec))
               (d (core:justification-detail just)))
           (or (and (hash-table-p d) (equal (gethash "source_ref" d) expected))
               (and (core:justification-rule-name just)
                    (string-equal (core:justification-rule-name just) (symbol-name spec))))))
        (t nil)))

(defun unjustify (predication-or-id &key justification (reason "joshua unjustify") agent-id)
  "Selectively withdraw a justification via Cartulary UNJUSTIFY.
Preserves canonical predication identity and enables clean restoration on re-TELL."
  (let* ((env (require-joshua-env))
         (kb (jenv-kb env))
         (cid (jenv-cluster-id env))
         (fid (resolve-fact-id env predication-or-id)))
    (unless fid
      (error 'joshua-error :message (format nil "Cannot unjustify ~S: not stored in database." predication-or-id)))
    (let ((target (engine:with-read-state (state kb cid)
                    (let* ((wm (engine:state-wm state))
                           (justs (remove-if #'core:justification-disabled-p
                                             (engine:wm-justifications-of wm fid))))
                      (if justification
                          (find-if (lambda (j) (justification-matches-spec-p j justification)) justs)
                          (first justs))))))
      (unless target
        (error 'joshua-error
               :message (format nil "No matching enabled justification~@[ ~S~] on ~S."
                                justification predication-or-id)))
      (let* ((res (core:unjustify kb cid (core:justification-id target)
                                  :reason reason
                                  :agent-id (or agent-id "joshua")))
             (canon (gethash fid (jenv-canonical-by-fid env)))
             (new-status (getf res :fact-status)))
        (when canon
          (let ((old-tv (%predication-truth-value canon))
                (new-tv (if (member new-status core:+live-fact-statuses+) *true* *unknown*)))
            (setf (%predication-truth-value canon) new-tv)
            (when (and (not (eq old-tv new-tv)) (jenv-truth-change-hook env))
              (funcall (jenv-truth-change-hook env) canon old-tv new-tv))))
        res))))

;;; Question handlers (for :do-questions t)

(defun define-question (predicate-name handler-fn)
  "Register a question handler function (lambda (goal env continuation)) for PREDICATE-NAME."
  (let* ((env (require-joshua-env))
         (slug (note-pred-symbol env predicate-name)))
    (setf (gethash slug (jenv-question-handlers env)) handler-fn)))

(defun undefine-question (predicate-name)
  (let* ((env (require-joshua-env))
         (slug (joshua-symbol->slug predicate-name)))
    (remhash slug (jenv-question-handlers env))))

;;; %ASK & ASK (continuation-passing unification: data -> backward rules -> questions)

(defun %ask (goal continuation &key (do-backward-rules t) (do-questions nil) (include-inferred t) (truth-value *true*))
  (unless (or (eql truth-value *true*) (eql truth-value *false*))
    (error 'joshua-error :message (format nil "Unsupported :TRUTH-VALUE ~S in ASK (expected *TRUE* or *FALSE*)." truth-value)))
  (let* ((env (require-joshua-env))
         (kb (jenv-kb env))
         (cid (jenv-cluster-id env))
         (pred (predication-maker goal))
         (stmt (predication-statement pred))
         (psym (first stmt))
         (is-atomic (not (and (symbolp psym)
                              (member (string-upcase (symbol-name psym)) '("AND" "OR" "NOT") :test #'string=))))
         (pslug (when is-atomic (note-pred-symbol env psym)))
         (delivered-keys (make-hash-table :test 'equal)))
    ;; Handle :truth-value *false* against LTMS-false canonical predications (never leak *true* matches)
    (when (eql truth-value *false*)
      (when is-atomic
        (let ((matches '()))
          (maphash (lambda (k canon)
                     (declare (ignore k))
                     (when (eql (predication-truth-value canon) *false*)
                       (let ((cstmt (predication-statement canon)))
                         (when (and (= (length cstmt) (length stmt))
                                    (string= (joshua-symbol->slug (first cstmt)) pslug))
                           (let ((fresh (freshen-statement-vars cstmt)))
                             (multiple-value-bind (subst ok) (unify-terms (rest stmt) (rest fresh) '())
                               (when ok
                                 (let ((bindings
                                         (loop for vsym in (collect-logic-var-symbols stmt)
                                               for val = (unify-deref vsym subst)
                                               collect (cons (logic-variable-name vsym) val))))
                                   (push (make-derivation :query pred
                                                          :truth-value *false*
                                                          :database-predication canon
                                                          :bindings bindings
                                                          :proof '((:ltms-false))
                                                          :source :data)
                                         matches)))))))))
                   (jenv-canonical-by-key env))
          (dolist (deriv (nreverse matches))
            (funcall continuation deriv))))
      (return-from %ask (values)))
    (multiple-value-bind (clause nary-tail) (compile-joshua-goal-to-cartulary env stmt)
      (flet ((handle-cartulary-match (q-env proof source)
               (let ((bindings (project-cartulary-env-to-joshua env q-env)))
                 ;; If N-ary goal, unify tail args with decoded JSON vector
                 (when nary-tail
                   (let ((raw-tail (cdr (assoc "?_nary_tail" q-env :test #'string=))))
                     (unless (and (vectorp raw-tail) (= (length raw-tail) (length nary-tail)))
                       (return-from handle-cartulary-match nil))
                     (let* ((decoded-tail (map 'list (lambda (el) (decode-json-arg env el)) raw-tail))
                            (init-subst (loop for (vn . val) in bindings
                                              for vsym = (find-if (lambda (s) (string= (logic-variable-name s) vn))
                                                                  (collect-logic-var-symbols stmt))
                                              when vsym collect (cons vsym val))))
                       (multiple-value-bind (new-subst ok) (unify-terms nary-tail decoded-tail init-subst)
                         (unless ok (return-from handle-cartulary-match nil))
                         (setf bindings
                               (loop for vsym in (collect-logic-var-symbols stmt)
                                     for val = (unify-deref vsym new-subst)
                                     unless (logic-variable-p val)
                                       collect (cons (logic-variable-name vsym) val)))))))
                 (let* ((fact (when (eq source :data) (extract-fact-from-proof proof)))
                        (db-pred (when fact (canonical-predication-for-fact env fact)))
                        (bkey (if fact
                                  (list :fact (core:fact-id fact) bindings)
                                  (list :bindings bindings)))
                        (rname (extract-backward-rule-from-proof proof)))
                   (unless (gethash bkey delivered-keys)
                     (setf (gethash bkey delivered-keys) t)
                     (funcall continuation
                              (make-derivation :query pred
                                               :truth-value *true*
                                               :database-predication db-pred
                                               :bindings bindings
                                               :proof proof
                                               :rule-name rname
                                               :source source)))))))
        ;; Single-pass query (Stages 1 & 2): stored/forward-derived data + optional backward rules.
        ;; For atomic goals without variable-bearing facts, eval-triple-clause yields all :data matches
        ;; before any :backward-rule matches, so both can stream directly (preserving early-exit).
        ;; When variable-bearing facts exist (Stage 1b) or for compound goals, defer :backward-rule
        ;; matches until after Stage 1 + Stage 1b so Stage 1 -> 1b -> 2 -> 3 order is preserved.
        (let* ((run-bw (and do-backward-rules include-inferred))
               (vfacts (when is-atomic (gethash pslug (jenv-var-facts-by-pred env))))
               (defer-bw-p (and run-bw (or (not is-atomic) (not (null vfacts)))))
               (deferred-bw '()))
          (core:ask-continuations
           kb cid clause
           (lambda (q-env proof)
             (let ((bw-p (and run-bw
                              (some (lambda (step)
                                      (and (consp step) (eq (first step) :backward-rule)))
                                    proof))))
               (cond ((not bw-p)
                      (handle-cartulary-match q-env proof :data))
                     (defer-bw-p
                      (push (cons q-env proof) deferred-bw))
                     (t
                      (handle-cartulary-match q-env proof :backward-rule)))))
           :include-inferred include-inferred
           :do-backward-rules run-bw)
          ;; Stage 1b: Variable-bearing stored facts for atomic goals (Robinson unification with fresh copy!)
          (when vfacts
            (let ((var-derivs '()))
              (engine:with-read-state (state kb cid)
                (let ((wm (engine:state-wm state)))
                  (dolist (vf vfacts)
                    (let* ((fid (predication-fact-id vf))
                           (fact (and fid (engine:wm-fact wm fid))))
                      (when (and fact (engine:live-fact-p fact))
                        (let ((fresh (freshen-statement-vars (predication-statement vf))))
                          (when (= (length fresh) (length stmt))
                            (multiple-value-bind (subst ok) (unify-terms (rest stmt) (rest fresh) '())
                              (when ok
                                (let ((bindings
                                        (loop for vsym in (collect-logic-var-symbols stmt)
                                              for val = (unify-deref vsym subst)
                                              collect (cons (logic-variable-name vsym) val))))
                                  (push (make-derivation :query pred
                                                         :truth-value *true*
                                                         :database-predication vf
                                                         :bindings bindings
                                                         :proof (list (list :fact fact))
                                                         :source :data)
                                        var-derivs)))))))))))
              (dolist (deriv (nreverse var-derivs))
                (funcall continuation deriv))))
          ;; Stage 2 (deferred backward rules, if any)
          (dolist (entry (nreverse deferred-bw))
            (handle-cartulary-match (car entry) (cdr entry) :backward-rule)))
        ;; Stage 3: Questions (ONLY when do-questions is true!)
        (when (and do-questions is-atomic)
          (alexandria:when-let ((qhandler (gethash pslug (jenv-question-handlers env))))
            (funcall qhandler pred env
                     (lambda (bindings &optional (qproof '(:question)))
                       (funcall continuation
                                (make-derivation :query pred
                                                 :truth-value *true*
                                                 :database-predication nil
                                                 :bindings bindings
                                                 :proof qproof
                                                 :source :question))))))))
    ;; Joshua 237.3 contract: ordinary completion returns zero values!
    (values)))

(defmacro ask (goal continuation &key (do-backward-rules t) (do-questions nil) (include-inferred t) (truth-value '*true*))
  "Continuation-passing Joshua ASK over Cartulary ASK-CONTINUATIONS.
Binds any ?var logic variables appearing in a literal [...] GOAL around CONTINUATION,
unwinding bindings on return or nonlocal exit."
  (let ((vars (when (and (consp goal)
                         (eq (first goal) 'predication-maker)
                         (= 2 (length goal))
                         (consp (second goal))
                         (eq (first (second goal)) 'quote))
                (collect-logic-var-symbols goal))))
    (if vars
        (let ((cont-sym (gensym "CONT"))
              (deriv-sym (gensym "DERIV"))
              (saved-syms (mapcar (lambda (v) (gensym (format nil "OLD-~A-" (symbol-name v)))) vars)))
          `(let ,(mapcar (lambda (v) `(,v nil)) vars)
             (declare (ignorable ,@vars))
             (let ((,cont-sym ,continuation))
               (%ask ,goal
                     (lambda (,deriv-sym)
                       (let ,(mapcar (lambda (s v) `(,s ,v)) saved-syms vars)
                         (unwind-protect
                              (progn
                                ,@(mapcar (lambda (v)
                                            `(setf ,v (derivation-binding ,deriv-sym ,(logic-variable-name v))))
                                          vars)
                                (funcall ,cont-sym ,deriv-sym))
                           ,@(mapcar (lambda (v s) `(setf ,v ,s)) vars saved-syms))))
                     :do-backward-rules ,do-backward-rules
                     :do-questions ,do-questions
                     :include-inferred ,include-inferred
                     :truth-value ,truth-value))))
        `(%ask ,goal ,continuation
               :do-backward-rules ,do-backward-rules
               :do-questions ,do-questions
               :include-inferred ,include-inferred
               :truth-value ,truth-value))))

;;; UNTELL (canonical fact or pattern matching without consulting questions)

(defun evict-canonical-predication (env fact-id)
  (alexandria:when-let ((c (gethash fact-id (jenv-canonical-by-fid env))))
    (setf (predication-in-database-p c) nil
          (%predication-truth-value c) *unknown*)
    (remhash (statement-canonical-key (predication-statement c)) (jenv-canonical-by-key env))
    (remhash fact-id (jenv-canonical-by-fid env))))

(defun untell (predication-or-pattern &key (reason "joshua untell") agent-id)
  "Permanently retract matching fact(s) from the active Cartulary cluster via Cartulary UNTELL.
Never consults backward rules or question handlers."
  (let* ((env (require-joshua-env))
         (kb (jenv-kb env))
         (cid (jenv-cluster-id env))
         (retracted '()))
    (cond
      ((stringp predication-or-pattern)
       (core:untell kb cid predication-or-pattern :reason reason :agent-id (or agent-id "joshua"))
       (evict-canonical-predication env predication-or-pattern)
       (list predication-or-pattern))
      (t
       (let ((p (predication-maker predication-or-pattern)))
         (if (and (not (predication-has-variables-p p)) (predication-canonical-p p) (predication-fact-id p))
             (untell (predication-fact-id p) :reason reason :agent-id agent-id)
             ;; Ask data matches only (no backward rules, no questions, no derived facts)
             (let ((matched-fids '()))
               (%ask p
                     (lambda (deriv)
                       (let ((dbp (ask-database-predication deriv)))
                         (when (and dbp (predication-fact-id dbp))
                           (pushnew (predication-fact-id dbp) matched-fids :test #'string=))))
                     :do-backward-rules nil
                     :do-questions nil
                     :include-inferred nil)
               (dolist (fid (nreverse matched-fids))
                 (when (engine:with-read-state (state kb cid)
                         (let ((wm (engine:state-wm state)))
                           (and (engine:wm-persisted-fact-p wm fid)
                                (engine:live-fact-p (engine:wm-fact wm fid)))))
                   (core:untell kb cid fid :reason reason :agent-id (or agent-id "joshua"))
                   (evict-canonical-predication env fid)
                   (push fid retracted)))
               (nreverse retracted))))))))

;;; EXPLAIN, CURRENT-JUSTIFICATION, ALL-JUSTIFICATIONS, DESTRUCTURE-JUSTIFICATION, CLEAR

(defun all-justifications (predication-or-fact-id &key include-disabled)
  "Return justifications for PREDICATION-OR-FACT-ID from the active Cartulary cluster."
  (let* ((env (require-joshua-env))
         (fid (resolve-fact-id env predication-or-fact-id)))
    (when fid
      (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
        (let* ((wm (engine:state-wm state))
               (all (copy-list (engine:wm-justifications-of wm fid))))
          (if include-disabled
              all
              (remove-if #'core:justification-disabled-p all)))))))

(defun current-justification (predication-or-fact-id)
  "Return the currently active supporting JUSTIFICATION for PREDICATION-OR-FACT-ID, or NIL if OUT."
  (let* ((env (require-joshua-env))
         (fid (resolve-fact-id env predication-or-fact-id)))
    (when fid
      (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
        (let ((wm (engine:state-wm state))
              (jtms (engine:state-jtms state)))
          (when (jtms:node-in-p jtms fid)
            (let ((support-jid (nth-value 2 (jtms:node-support-info jtms fid))))
              (or (and support-jid (engine:wm-justification wm support-jid))
                  (first (remove-if #'core:justification-disabled-p
                                    (engine:wm-justifications-of wm fid)))))))))))

(defun destructure-justification (justification)
  "Destructure a Cartulary JUSTIFICATION into Joshua's 5 values:
(values mnemonic supportee true-supporters false-supporters unknown-supporters)."
  (let ((env (require-joshua-env)))
    (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
      (let* ((wm (engine:state-wm state))
             (fid (core:justification-fact-id justification))
             (fact (engine:wm-fact wm fid))
             (supportee (when fact (canonical-predication-for-fact env fact)))
             (mnemonic (cond ((core:justification-rule-name justification)
                              (intern (string-upcase (core:justification-rule-name justification)) *package*))
                             ((eq (core:justification-support justification) :source)
                              :premise)
                             (t (core:justification-support justification))))
             (true-sup (loop for aid in (core:justification-antecedents justification)
                             for af = (engine:wm-fact wm aid)
                             when af collect (canonical-predication-for-fact env af)))
             (out-sup (loop for aid in (core:justification-out-antecedents justification)
                            for af = (engine:wm-fact wm aid)
                            when af collect (canonical-predication-for-fact env af))))
        (values mnemonic supportee true-sup nil out-sup)))))

(defun print-explanation-tree (tree stream depth &optional (indent 0))
  (when (and tree (> depth 0) (hash-table-p tree))
    (let* ((fid (gethash "fact_id" tree))
           (label (gethash "label" tree))
           (support (gethash "support" tree))
           (rule (gethash "rule" tree))
           (source (gethash "source" tree))
           (ants (gethash "antecedents" tree)))
      (dotimes (i indent) (write-string "  " stream))
      (format stream "~A [~A] (~A~@[ rule=~A~]~@[ source=~A~])~%"
              fid label support
              (unless (or (null rule) (core:json-null-p rule)) rule)
              (unless (or (null source) (core:json-null-p source)) source))
      (when (and (> depth 1) (or (vectorp ants) (listp ants)))
        (map nil (lambda (child)
                   (print-explanation-tree child stream (1- depth) (1+ indent)))
             ants)))))

(defun explain (predication-or-fact-id &optional (depth 3) (stream *standard-output*))
  "Explain PREDICATION-OR-FACT-ID via Cartulary EXPLAIN, printing to STREAM when non-nil."
  (let* ((env (require-joshua-env))
         (fid (resolve-fact-id env predication-or-fact-id)))
    (unless fid
      (error 'joshua-error :message (format nil "Cannot explain ~S: not in database." predication-or-fact-id)))
    (let ((res (core:explain (jenv-kb env) (jenv-cluster-id env) fid)))
      (when stream
        (print-explanation-tree (getf res :tree) stream depth 0))
      res)))

(defun clear (&optional (clear-database t) (undefine-rules nil))
  "Clear facts/entities (and optionally rules) in the active Cartulary Joshua cluster."
  (let* ((env (require-joshua-env))
         (kb (jenv-kb env))
         (cid (jenv-cluster-id env)))
    (engine:with-cluster-lock (kb cid)
      (let* ((state (engine:ensure-cluster-state kb cid))
             (snap (engine:state-snapshot state))
             (old-cluster (core:snapshot-cluster snap))
             (new-cluster (core:copy-record-with old-cluster
                                                 :version (1+ (core:cluster-version old-cluster))
                                                 :last-commit nil))
             (new-snap (core:make-cluster-snapshot
                        :cluster new-cluster
                        :entities (if clear-database '() (core:snapshot-entities snap))
                        :facts (if clear-database '() (core:snapshot-facts snap))
                        :justifications (if clear-database '() (core:snapshot-justifications snap))
                        :schema-cards (core:snapshot-schema-cards snap)
                        :predicate-defs (core:snapshot-predicate-defs snap)
                        :anchors (if clear-database '() (core:snapshot-anchors snap))
                        :cq-resolutions (core:snapshot-cq-resolutions snap)
                        :alignments (core:snapshot-alignments snap)
                        :profiles (core:snapshot-profiles snap)
                        :derivations (core:snapshot-derivations snap)
                        :rules (if undefine-rules '() (core:snapshot-rules snap)))))
        (engine:reset-cluster-snapshot kb cid new-snap :if-exists :replace)))
    (when clear-database
      (clrhash (jenv-canonical-by-key env))
      (clrhash (jenv-canonical-by-fid env))
      (clrhash (jenv-var-facts-by-pred env))
      (clrhash (jenv-ltms-false-keys env))
      (setf (jenv-ltms env) (ltms:make-ltms)))
    (when undefine-rules
      (clrhash (jenv-proc-forward-rules env)))
    t))

;;; LTMS clause & contradiction helpers

(defun add-ltms-clause (literals &key mnemonic)
  "Add a clausal LTMS constraint over signed Joshua predications ((:pos pred) (:neg pred) ...)."
  (let* ((env (require-joshua-env))
         (norm-lits (mapcar (lambda (lit)
                              (destructuring-bind (sign pred-form) lit
                                (let* ((p (predication-maker pred-form))
                                       (key (format nil "~S" (statement-canonical-key (predication-statement p)))))
                                  (list sign key))))
                            literals)))
    (ltms:add-clause (jenv-ltms env) norm-lits :mnemonic mnemonic)
    (ltms:propagate (jenv-ltms env))))

(defun joshua-contradictions ()
  "Return any active LTMS contradictions in the current Joshua environment."
  (ltms:ltms-contradictions (jenv-ltms (require-joshua-env))))
