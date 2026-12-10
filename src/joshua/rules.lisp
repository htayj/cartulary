(in-package #:cartulary.joshua)

;;; DEFRULE: Compiles :FORWARD and :BACKWARD Joshua rules into Cartulary DEFINE-RULE!
;;; Also supports procedural :FORWARD rules with enqueue-time importance priority-queue draining
;;; (for Joshua 237.3 forward scheduling conformance where higher-importance bodies may retract
;;; lower-importance triggers before they run).

(defstruct (proc-forward-rule (:copier nil))
  (name nil :type symbol)
  (importance-fn nil)
  (body-stmt nil)
  (vars '() :type list)
  (action-fn nil)
  (fired-keys (make-hash-table :test 'equal)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun predication-form-p (form)
    (and (consp form)
         (eq (first form) 'predication-maker)
         (= 2 (length form))
         (consp (second form))
         (eq (first (second form)) 'quote)))

  (defun declarative-head-p (form)
    "True when THEN form is a bracketed predication [p ...] or [and [p1 ...] [p2 ...]]."
    (when (predication-form-p form)
      (let ((stmt (unwrap-predication-form form)))
        (and (consp stmt)
             (symbolp (first stmt))
             (if (string-equal (symbol-name (first stmt)) "AND")
                 (every (lambda (sub) (and (consp sub) (symbolp (first sub)))) (rest stmt))
                 t)))))

  (defun keyword-symbol-equal (sym expected)
    (and (symbolp sym) (string-equal (symbol-name sym) expected)))

  (defun parse-defrule-clauses (clauses)
    "Parse (IF body THEN head...) -> (values if-form then-forms)."
    (unless (and (>= (length clauses) 4)
                 (keyword-symbol-equal (first clauses) "IF")
                 (keyword-symbol-equal (third clauses) "THEN"))
      (error "DEFRULE expects: IF <body-pattern> THEN <head-or-actions>, got ~S." clauses))
    (values (second clauses) (nthcdr 3 clauses))))

(defun compile-head-triple-for-cartulary (env stmt)
  "Compile a single Joshua head predication statement into a Cartulary rule head plist."
  (let* ((psym (first stmt))
         (args (rest stmt))
         (pslug (note-pred-symbol env psym))
         (arity (length args)))
    (dolist (a args) (note-entity-symbol env a))
    (cond
      ((= arity 0)
       (list :subject "joshua-world" :predicate pslug :object (list :literal t :boolean)))
      ((= arity 1)
       (list :subject (compile-joshua-term-for-query env (first args))
             :predicate pslug
             :object (list :literal t :boolean)))
      ((= arity 2)
       (let* ((a1 (first args))
              (a2 (second args))
              (obj (if (logic-variable-p a2)
                       (logic-variable-name a2)
                       (compile-joshua-term-for-query env a2 :object-p t))))
         (list :subject (compile-joshua-term-for-query env a1)
               :predicate pslug
               :object obj)))
      (t
       (error 'joshua-error
              :message (format nil "Declarative Cartulary rule head supports arity 0..2, got ~S." stmt))))))

(defun compile-rule-head-for-cartulary (env head-stmt)
  (if (and (symbolp (first head-stmt)) (string-equal (symbol-name (first head-stmt)) "AND"))
      (mapcar (lambda (sub) (compile-head-triple-for-cartulary env sub)) (rest head-stmt))
      (compile-head-triple-for-cartulary env head-stmt)))

(defun register-declarative-rule (env name direction importance body-stmt head-stmt description)
  (let* ((rslug (joshua-symbol->slug name))
         (dir (cond ((member (string-upcase (symbol-name direction)) '("FORWARD") :test #'string=) :forward)
                    ((member (string-upcase (symbol-name direction)) '("BACKWARD") :test #'string=) :backward)
                    (t (error 'joshua-error :message (format nil "Unknown rule direction ~S." direction)))))
         (imp (if (functionp importance) (funcall importance) importance))
         (compiled-body (compile-joshua-goal-to-cartulary env body-stmt))
         (compiled-head (compile-rule-head-for-cartulary env head-stmt)))
    ;; Also register all constant symbols mentioned in body for exact EQ round-trip
    (labels ((note-syms (s)
               (when (consp s)
                 (unless (member (string-upcase (symbol-name (first s))) '("AND" "OR" "NOT") :test #'string=)
                   (note-pred-symbol env (first s))
                   (dolist (a (rest s))
                     (if (consp a) (note-syms a) (note-entity-symbol env a))))
                 (when (member (string-upcase (symbol-name (first s))) '("AND" "OR" "NOT") :test #'string=)
                   (dolist (sub (rest s)) (note-syms sub))))))
      (note-syms body-stmt)
      (note-syms head-stmt))
    (core:define-rule (jenv-kb env) (jenv-cluster-id env) rslug
                      :direction dir
                      :importance imp
                      :body compiled-body
                      :head compiled-head
                      :enabled t
                      :description description
                      :agent-id "joshua")))

;;; Procedural forward rule priority-queue drain (Joshua 237.3 forward scheduling!)

(defun activation-still-supported-p (env fact-ids)
  (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
    (let ((wm (engine:state-wm state)))
      (every (lambda (fid)
               (let ((f (engine::wm-fact wm fid)))
                 (and f (engine::live-fact-p f))))
             fact-ids))))

(defun collect-proof-fact-ids (proof)
  (let ((fids '()))
    (labels ((walk (steps)
               (dolist (s steps)
                 (case (first s)
                   (:fact (pushnew (core:fact-id (second s)) fids :test #'string=))
                   (:inverse (pushnew (core:fact-id (third s)) fids :test #'string=))
                   (:backward-rule (walk (sixth s)))))))
      (walk proof)
      fids)))

(defun drain-procedural-forward-rules (env)
  "Queue eligible procedural :forward rule activations snapshotting importance at enqueue time,
drain in descending importance order, and verify support is still live before firing each activation."
  (when (zerop (hash-table-count (jenv-proc-forward-rules env)))
    (return-from drain-procedural-forward-rules nil))
  (let ((jenv-prev (jenv-in-drain-p env)))
    (setf (jenv-in-drain-p env) t)
    (unwind-protect
         (loop
           (let ((queue '()))
             ;; Enqueue all new eligible activations, snapshotting importance NOW
             (maphash
              (lambda (rname rule)
                (declare (ignore rname))
                (let ((goal (predication-maker (proc-forward-rule-body-stmt rule))))
                  (%ask goal
                        (lambda (deriv)
                          (let* ((bindings (sort (copy-list (ask-bindings deriv)) #'string< :key #'car))
                                 (support-fids (sort (copy-list (collect-proof-fact-ids (ask-proof deriv))) #'string<))
                                 (fkey (list bindings support-fids)))
                            (unless (gethash fkey (proc-forward-rule-fired-keys rule))
                              (let ((imp (funcall (proc-forward-rule-importance-fn rule))))
                                (push (list imp rule bindings support-fids fkey) queue)))))
                        :do-backward-rules nil
                        :do-questions nil
                        :include-inferred t)))
              (jenv-proc-forward-rules env))
             (when (null queue)
               (return))
             ;; Sort descending by enqueue-time importance (tie-break by rule name)
             (setf queue (stable-sort queue
                                      (lambda (a b)
                                        (or (> (first a) (first b))
                                            (and (= (first a) (first b))
                                                 (string< (symbol-name (proc-forward-rule-name (second a)))
                                                          (symbol-name (proc-forward-rule-name (second b)))))))))
             ;; Drain queued activations, rechecking support live status before each firing!
             (let ((any-fired nil))
               (dolist (item queue)
                 (destructuring-bind (imp rule bindings support-fids fkey) item
                   (declare (ignore imp))
                   (when (and (not (gethash fkey (proc-forward-rule-fired-keys rule)))
                              (activation-still-supported-p env support-fids))
                     (setf (gethash fkey (proc-forward-rule-fired-keys rule)) t
                           any-fired t)
                     (funcall (proc-forward-rule-action-fn rule) bindings))))
               (unless any-fired (return)))))
      (setf (jenv-in-drain-p env) jenv-prev))))

(setf *forward-drain-hook* #'drain-procedural-forward-rules)

;;; Public DEFRULE, UNDEFRULE, LIST-RULES

(defmacro defrule (name (direction &key (importance 0) documentation) &rest clauses)
  "Define a Joshua :FORWARD or :BACKWARD rule.
Declarative predication heads compile directly into Cartulary DEFINE-RULE.
Procedural :FORWARD rule bodies run in descending enqueue-time importance order with support re-checking."
  (multiple-value-bind (if-form then-forms) (parse-defrule-clauses clauses)
    (let ((body-stmt (unwrap-predication-form if-form))
          (is-decl (and (= 1 (length then-forms)) (declarative-head-p (first then-forms)))))
      (if is-decl
          (let ((head-stmt (unwrap-predication-form (first then-forms))))
            `(let ((env (require-joshua-env)))
               (register-declarative-rule env ',name ',direction ,importance
                                          ',body-stmt ',head-stmt ,documentation)))
          ;; Procedural :forward rule
          (let* ((vars (collect-logic-var-symbols body-stmt))
                 (bind-sym (gensym "BINDINGS")))
            `(let ((env (require-joshua-env)))
               (setf (gethash ',name (jenv-proc-forward-rules env))
                     (make-proc-forward-rule
                      :name ',name
                      :importance-fn (lambda () ,importance)
                      :body-stmt ',body-stmt
                      :vars ',vars
                      :action-fn (lambda (,bind-sym)
                                   (declare (ignorable ,bind-sym))
                                   (let ,(mapcar (lambda (v)
                                                   `(,v (cdr (assoc ,(logic-variable-name v) ,bind-sym :test #'string=))))
                                                 vars)
                                     (declare (ignorable ,@vars))
                                     ,@then-forms))))
               (drain-procedural-forward-rules env)
               ',name))))))

(defun undefrule (name)
  "Remove rule NAME from the active Cartulary cluster (and procedural forward rules)."
  (let ((env (require-joshua-env)))
    (remhash name (jenv-proc-forward-rules env))
    (handler-case
        (core:undefine-rule (jenv-kb env) (jenv-cluster-id env) (joshua-symbol->slug name)
                            :agent-id "joshua")
      (core:not-found () nil))
    t))

(defun list-rules (&key direction (enabled-only t))
  "List rules defined in the active Cartulary cluster."
  (let ((env (require-joshua-env)))
    (core:list-rules (jenv-kb env) (jenv-cluster-id env)
                     :direction direction
                     :enabled-only enabled-only)))
