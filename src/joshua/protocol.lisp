(in-package #:cartulary.joshua)

;;; Context, Predicate Models, Statement <-> Cartulary Triple Mapping,
;;; Unification, and the Protocol of Inference (TELL, UNJUSTIFY, UNTELL, ASK, EXPLAIN, CLEAR).

(defvar *current-kb* nil
  "Active Cartulary KNOWLEDGE-BASE for Joshua operations.")

(defvar *current-cluster* nil
  "Active Cartulary cluster-id (string) or CLUSTER for Joshua operations.")

(defvar *joshua-envs* (make-hash-table :test 'equal)
  "Per-(kb . cluster-id) Joshua runtime environments.")

(defvar *joshua-env-lock* (bt:make-lock "joshua-envs"))

(defvar *forward-drain-hook* nil
  "Hook bound by rules.lisp: (fn env) to drain procedural forward rules after TELL.")

(defvar *global-predicate-defs* (make-hash-table :test 'eq)
  "Top-level predicate model definitions registered outside WITH-JOSHUA-KB.")

(defstruct (joshua-predicate-model (:copier nil))
  (name nil :type symbol)
  (slug "" :type string)
  (arg-names '() :type list)
  (arity 0 :type integer)
  (mixins '() :type list)
  (tms :default :type keyword) ; :default | :ltms
  (no-variables-p nil :type boolean))

(defstruct (joshua-env (:conc-name jenv-) (:copier nil))
  (kb nil)
  (cluster-id "" :type string)
  (predicates (make-hash-table :test 'equal))        ; pred-slug -> joshua-predicate-model
  (pred-slug->sym (make-hash-table :test 'equal))    ; pred-slug -> Lisp symbol
  (slug->sym (make-hash-table :test 'equal))         ; entity-slug -> Lisp symbol
  (canonical-by-key (make-hash-table :test 'equal))  ; statement-key -> canonical predication
  (canonical-by-fid (make-hash-table :test 'equal))  ; fact-id -> canonical predication
  (var-facts-by-pred (make-hash-table :test 'equal)) ; pred-slug -> list of canonical variable-bearing predications
  (question-handlers (make-hash-table :test 'equal)) ; pred-slug -> fn(goal env continuation)
  (proc-forward-rules (make-hash-table :test 'eq))   ; rule-name -> proc-forward-rule
  (ltms (ltms:make-ltms))                            ; optional clausal LTMS for false/contradiction/clauses
  (ltms-false-keys (make-hash-table :test 'equal))   ; statement-key -> t when asserted *false*
  (in-drain-p nil :type boolean)
  (truth-change-hook nil))

(defun current-cluster-id ()
  (cond ((stringp *current-cluster*) *current-cluster*)
        ((typep *current-cluster* 'core:cluster) (core:cluster-id *current-cluster*))
        (t nil)))

(defun require-joshua-env ()
  (let ((kb *current-kb*)
        (cid (current-cluster-id)))
    (unless (and kb cid)
      (error 'no-current-joshua-kb))
    (let ((key (cons kb cid)))
      (bt:with-lock-held (*joshua-env-lock*)
        (or (gethash key *joshua-envs*)
            (setf (gethash key *joshua-envs*)
                  (make-joshua-env :kb kb :cluster-id cid)))))))

(defun ensure-cluster-exists (kb cluster-id)
  (handler-case (engine:find-cluster kb cluster-id)
    (core:cluster-not-found ()
      (engine:create-cluster kb :id cluster-id :layer-kind :general
                                :description "Joshua inference cluster"
                                :agent-id "joshua")
      (engine:find-cluster kb cluster-id))))

(defmacro with-joshua-kb ((kb cluster &key (ensure-cluster t)) &body body)
  "Bind *CURRENT-KB* and *CURRENT-CLUSTER* for Joshua inference operations."
  (let ((kb-sym (gensym "KB"))
        (cl-sym (gensym "CL"))
        (cid-sym (gensym "CID")))
    `(let* ((,kb-sym ,kb)
            (,cl-sym ,cluster)
            (,cid-sym (if (typep ,cl-sym 'core:cluster) (core:cluster-id ,cl-sym) ,cl-sym)))
       ,@(when ensure-cluster
           `((ensure-cluster-exists ,kb-sym ,cid-sym)))
       (let ((*current-kb* ,kb-sym)
             (*current-cluster* ,cid-sym))
         ,@body))))

;;; Symbol <-> Slug bidirectional mapping (preserves exact EQ symbol identity!)

(defun joshua-symbol->slug (sym)
  (let ((s (core:slugify (symbol-name sym))))
    (if (core:valid-slug-p s)
        s
        (error 'joshua-error :message (format nil "Cannot derive Cartulary slug from symbol ~S." sym)))))

(defun note-entity-symbol (env sym)
  (when (and (symbolp sym) (not (null sym)) (not (eq sym t)) (not (keywordp sym))
             (not (logic-variable-p sym)) (not (anonymous-variable-p sym)))
    (let ((slug (joshua-symbol->slug sym)))
      (setf (gethash slug (jenv-slug->sym env)) sym)
      slug)))

(defun note-pred-symbol (env sym)
  (let ((slug (joshua-symbol->slug sym)))
    (setf (gethash slug (jenv-pred-slug->sym env)) sym)
    slug))

(defun slug->entity-symbol (env slug)
  (or (gethash slug (jenv-slug->sym env))
      (intern (string-upcase slug) *package*)))

(defun slug->pred-symbol (env slug)
  (or (gethash slug (jenv-pred-slug->sym env))
      (intern (string-upcase slug) *package*)))

(defun qid->joshua-symbol (env qid)
  (if (core:valid-qid-p qid)
      (slug->entity-symbol env (core:qid-slug qid))
      (slug->entity-symbol env qid)))

;;; Predicate models

(defun mixin-name-matches-p (sym target)
  (and (symbolp sym) (string-equal (symbol-name sym) target)))

(defun register-predicate-model (name arg-names mixins &optional env)
  (let* ((slug (joshua-symbol->slug name))
         (ltms-p (some (lambda (m) (mixin-name-matches-p m "LTMS-PREDICATE-MODEL")) mixins))
         (no-vars-p (some (lambda (m) (mixin-name-matches-p m "NO-VARIABLES-IN-DATA-MIXIN")) mixins))
         (model (make-joshua-predicate-model :name name
                                             :slug slug
                                             :arg-names (copy-list arg-names)
                                             :arity (length arg-names)
                                             :mixins (copy-list mixins)
                                             :tms (if ltms-p :ltms :default)
                                             :no-variables-p (and no-vars-p t))))
    (if env
        (progn
          (setf (gethash slug (jenv-predicates env)) model
                (gethash slug (jenv-pred-slug->sym env)) name)
          ;; Persist predicate-def in the active Cartulary cluster
          (let* ((arity (length arg-names))
                 (vk (cond ((<= arity 1) :literal)
                           ((= arity 2) :entity)
                           (t :literal)))
                 (dt (cond ((<= arity 1) :boolean)
                           ((= arity 2) nil)
                           (t :json)))
                 (spec (append (list :slug slug
                                     :cardinality :multi
                                     :value-kind vk
                                     :description (format nil "Joshua predicate (~A ~{~A~^ ~}) [~(~A~)]"
                                                          name arg-names (if ltms-p :ltms :default)))
                               (when dt (list :literal-datatype dt)))))
            ;; Only declare predicate-def if not already declared with a different value-kind
            (let ((existing (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
                              (engine:wm-predicate-def (engine:state-wm state) slug))))
              (unless existing
                ;; Don't lock binary predicates to :entity if they might carry literal values;
                ;; declare :entity only when arity=2? Wait: binary Joshua predicates can carry literals too!
                ;; E.g. [age alice 30] or [label x "foo"]!
                ;; Let's inspect: Cartulary checks value-kind strictly on declared predicate-defs!
                ;; If we only enforce value-kind when arity != 2 or register schema metadata cleanly:
                (when (/= arity 2)
                  (engine:define-type (jenv-kb env) (jenv-cluster-id env) "joshua-predicate-schema"
                                      :meta-kind :general
                                      :expected-predicates (list spec)
                                      :agent-id "joshua"))))))
        (setf (gethash name *global-predicate-defs*) model))
    model))

(defun find-predicate-model (env pred-sym)
  (let ((slug (joshua-symbol->slug pred-sym)))
    (or (gethash slug (jenv-predicates env))
        (gethash pred-sym *global-predicate-defs*))))

(defmacro define-predicate (name (&rest arg-names) &optional mixins)
  "Register a Joshua predicate model (default-predicate-model, ltms-predicate-model, no-variables-in-data-mixin)."
  `(let ((env (when (and *current-kb* (current-cluster-id)) (require-joshua-env))))
     (register-predicate-model ',name ',arg-names ',mixins env)))

;;; Ground & N-ary Statement <-> Cartulary Triple encoding/decoding

(defun encode-json-arg (env arg)
  (cond ((logic-variable-p arg) (core:json-object "var" (logic-variable-name arg)))
        ((anonymous-variable-p arg) (core:json-object "var" "?_"))
        ((and (symbolp arg) (not (null arg)) (not (eq arg t)))
         (core:json-object "sym" (note-entity-symbol env arg)))
        (t arg)))

(defun decode-json-arg (env val)
  (cond ((hash-table-p val)
         (cond ((nth-value 1 (gethash "sym" val))
                (slug->entity-symbol env (gethash "sym" val)))
               ((nth-value 1 (gethash "var" val))
                (intern (string-upcase (gethash "var" val)) *package*))
               (t val)))
        (t val)))

(defun joshua-arg->cartulary-object (env arg)
  "Encode a binary predication's 2nd argument into a Cartulary OBJECT-REF."
  (cond ((and (symbolp arg) (not (null arg)) (not (eq arg t)) (not (keywordp arg)))
         (core:make-entity-object (core:make-qid (jenv-cluster-id env) (note-entity-symbol env arg))))
        ((integerp arg) (core:make-literal-object arg :integer))
        ((realp arg) (core:make-literal-object arg :decimal))
        ((or (eq arg t) (null arg)) (core:make-literal-object arg :boolean))
        ((stringp arg) (core:make-literal-object arg :string))
        ((keywordp arg) (core:make-literal-object (symbol-name arg) :string))
        (t (core:make-literal-object arg :json))))

(defun cartulary-object->joshua-arg (env obj-ref)
  (cond ((core:entity-object-p obj-ref)
         (qid->joshua-symbol env (core:object-qid obj-ref)))
        ((core:literal-object-p obj-ref)
         (core:object-literal-value obj-ref))
        (t nil)))

(defun ground-statement->triple (env statement)
  "Convert a ground Joshua statement (pred a1 ...) into (values subject-qid pred-slug object-ref)."
  (let* ((cid (jenv-cluster-id env))
         (pred (first statement))
         (args (rest statement))
         (pred-slug (note-pred-symbol env pred))
         (arity (length args)))
    (cond
      ((= arity 0)
       (values (core:make-qid cid "joshua-world")
               pred-slug
               (core:make-literal-object t :boolean)))
      ((= arity 1)
       (let ((a1 (first args)))
         (unless (and (symbolp a1) (not (null a1)) (not (eq a1 t)))
           (error 'joshua-error :message (format nil "Unary predication argument ~S must be a symbol." a1)))
         (values (core:make-qid cid (note-entity-symbol env a1))
                 pred-slug
                 (core:make-literal-object t :boolean))))
      ((= arity 2)
       (let ((a1 (first args))
             (a2 (second args)))
         (let ((subj-slug (if (and (symbolp a1) (not (null a1)) (not (eq a1 t)))
                              (note-entity-symbol env a1)
                              (core:slugify (princ-to-string a1)))))
           (values (core:make-qid cid subj-slug)
                   pred-slug
                   (joshua-arg->cartulary-object env a2)))))
      (t
       ;; N-ary (arity >= 3): subject = arg1, object = JSON vector of encoded tail args
       (let* ((a1 (first args))
              (subj-slug (if (and (symbolp a1) (not (null a1)) (not (eq a1 t)))
                             (note-entity-symbol env a1)
                             (core:slugify (princ-to-string a1))))
              (tail-vec (map 'vector (lambda (a) (encode-json-arg env a)) (rest args))))
         (values (core:make-qid cid subj-slug)
                 pred-slug
                 (core:make-literal-object tail-vec :json)))))))

(defun fact->joshua-statement (env fact)
  "Reconstruct a Joshua statement list from a Cartulary FACT."
  (let* ((pred-slug (core:fact-predicate fact))
         (pred-sym (slug->pred-symbol env pred-slug))
         (model (gethash pred-slug (jenv-predicates env)))
         (subj-slug (core:qid-slug (core:fact-subject fact)))
         (obj (core:fact-object fact)))
    ;; Variable-bearing fact stored as JSON payload
    (when (and (core:literal-object-p obj)
               (eq (core:object-literal-datatype obj) :json)
               (hash-table-p (core:object-literal-value obj))
               (gethash "_joshua_var_stmt" (core:object-literal-value obj)))
      (let ((vec (gethash "_joshua_var_stmt" (core:object-literal-value obj))))
        (return-from fact->joshua-statement
          (cons pred-sym (map 'list (lambda (el) (decode-json-arg env el)) vec)))))
    (cond
      ((and model (= 0 (joshua-predicate-model-arity model)))
       (list pred-sym))
      ((and model (= 1 (joshua-predicate-model-arity model)))
       (list pred-sym (slug->entity-symbol env subj-slug)))
      ((and (core:literal-object-p obj)
            (eq (core:object-literal-datatype obj) :json)
            (vectorp (core:object-literal-value obj))
            (or (null model) (>= (joshua-predicate-model-arity model) 3)))
       (list* pred-sym
              (slug->entity-symbol env subj-slug)
              (map 'list (lambda (el) (decode-json-arg env el)) (core:object-literal-value obj))))
      ((and (null model) (string= subj-slug "joshua-world")
            (core:literal-object-p obj) (eq (core:object-literal-datatype obj) :boolean)
            (eq (core:object-literal-value obj) t))
       (list pred-sym))
      (t
       (list pred-sym
             (slug->entity-symbol env subj-slug)
             (cartulary-object->joshua-arg env obj))))))

;;; Canonical predication identity (variant-equivalent key)

(defun statement-canonical-key (statement)
  "Canonical structural key for STATEMENT (alpha-renaming logic variables to ?_0, ?_1, ...)."
  (let ((var-map (make-hash-table :test 'equal))
        (next 0))
    (labels ((norm (x)
               (cond ((anonymous-variable-p x) (list :anon (incf next)))
                     ((logic-variable-p x)
                      (let ((name (logic-variable-name x)))
                        (or (gethash name var-map)
                            (setf (gethash name var-map) (list :var (incf next))))))
                     ((consp x) (cons (norm (car x)) (norm (cdr x))))
                     ((symbolp x) (list :sym (joshua-symbol->slug x)))
                     (t x))))
      (norm statement))))

(defun ensure-canonical-predication (env pred &optional fact-id)
  "Return (values canonical-pred new-entry-p) for PRED in ENV."
  (let* ((stmt (predication-statement pred))
         (key (statement-canonical-key stmt))
         (existing (gethash key (jenv-canonical-by-key env))))
    (cond
      (existing
       (when (and fact-id (null (predication-fact-id existing)))
         (setf (predication-fact-id existing) fact-id
               (gethash fact-id (jenv-canonical-by-fid env)) existing))
       (values existing nil))
      (t
       (let ((canon (make-instance 'predication
                                   :statement stmt
                                   :truth-value *unknown*
                                   :fact-id fact-id
                                   :cluster-id (jenv-cluster-id env)
                                   :in-database-p t
                                   :has-variables-p (predication-has-variables-p pred)
                                   :canonical-p t)))
         (setf (gethash key (jenv-canonical-by-key env)) canon)
         (when fact-id
           (setf (gethash fact-id (jenv-canonical-by-fid env)) canon))
         (values canon t))))))

(defun canonical-predication-for-fact (env fact)
  "Look up or synthesize the canonical PREDICATION for a Cartulary FACT."
  (let ((fid (core:fact-id fact)))
    (or (gethash fid (jenv-canonical-by-fid env))
        (let* ((stmt (fact->joshua-statement env fact))
               (p (predication-maker stmt)))
          (multiple-value-bind (canon newp) (ensure-canonical-predication env p fid)
            (declare (ignore newp))
            (setf (predication-fact-id canon) fid
                  (gethash fid (jenv-canonical-by-fid env)) canon
                  (%predication-truth-value canon)
                  (if (engine:live-fact-p fact) *true* *unknown*))
            canon)))))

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

;;; Robinson unification (for N-ary patterns & variable-bearing stored facts)

(defun unify-deref (term subst)
  (loop while (and (symbolp term)
                   (not (null term))
                   (let ((cell (assoc term subst :test #'eq)))
                     (when cell (setf term (cdr cell)) t))))
  term)

(defun unify-occurs-p (var term subst)
  "True when logic variable VAR occurs anywhere in TERM under SUBST."
  (let ((t-val (unify-deref term subst)))
    (cond ((eq var t-val) t)
          ((consp t-val)
           (or (unify-occurs-p var (car t-val) subst)
               (unify-occurs-p var (cdr t-val) subst)))
          (t nil))))

(defun unify-terms (a b subst)
  "Unify terms A and B under alist SUBST with occurs check. → (values new-subst ok-p)."
  (let ((x (unify-deref a subst))
        (y (unify-deref b subst)))
    (cond
      ((or (anonymous-variable-p x) (anonymous-variable-p y))
       (values subst t))
      ((and (symbolp x) (symbolp y) (eq x y))
       (values subst t))
      ((logic-variable-p x)
       (if (unify-occurs-p x y subst)
           (values nil nil)
           (values (acons x y subst) t)))
      ((logic-variable-p y)
       (if (unify-occurs-p y x subst)
           (values nil nil)
           (values (acons y x subst) t)))
      ((and (consp x) (consp y))
       (multiple-value-bind (s1 ok1) (unify-terms (car x) (car y) subst)
         (if ok1 (unify-terms (cdr x) (cdr y) s1) (values nil nil))))
      ((and (realp x) (realp y))
       (if (= x y) (values subst t) (values nil nil)))
      ((and (stringp x) (stringp y))
       (if (string= x y) (values subst t) (values nil nil)))
      ((equal x y)
       (values subst t))
      (t (values nil nil)))))

(defun freshen-statement-vars (stmt)
  "Replace all logic variables in STMT with fresh gensym ?-variables so stored statements are never mutated."
  (let ((map (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (cond ((anonymous-variable-p x)
                      (gensym "?_F"))
                     ((logic-variable-p x)
                      (or (gethash x map)
                          (setf (gethash x map) (gensym (format nil "?_F_~A_" (subseq (symbol-name x) 1))))))
                     ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     (t x))))
      (walk stmt))))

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

;;; UNTELL (canonical fact or pattern matching without consulting questions)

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
       (alexandria:when-let ((c (gethash predication-or-pattern (jenv-canonical-by-fid env))))
         (setf (predication-in-database-p c) nil
               (%predication-truth-value c) *unknown*)
         (remhash (statement-canonical-key (predication-statement c)) (jenv-canonical-by-key env))
         (remhash predication-or-pattern (jenv-canonical-by-fid env)))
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
                   (alexandria:when-let ((c (gethash fid (jenv-canonical-by-fid env))))
                     (setf (predication-in-database-p c) nil
                           (%predication-truth-value c) *unknown*)
                     (remhash (statement-canonical-key (predication-statement c)) (jenv-canonical-by-key env))
                     (remhash fid (jenv-canonical-by-fid env)))
                   (push fid retracted)))
               (nreverse retracted))))))))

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

;;; Goal compilation to Cartulary query AST (for binary/unary/compound goals)

(defun compile-joshua-term-for-query (env term &key object-p)
  (cond ((anonymous-variable-p term) "_")
        ((logic-variable-p term) (logic-variable-name term))
        ((and (symbolp term) (not (null term)) (not (eq term t)) (not (keywordp term)))
         (let ((slug (note-entity-symbol env term)))
           (if object-p
               (list :entity slug)
               slug)))
        (object-p
         (cond ((integerp term) (list :literal term :integer))
               ((realp term) (list :literal term :decimal))
               ((or (eq term t) (null term)) (list :literal term :boolean))
               ((stringp term) (list :literal term :string))
               ((keywordp term) (list :literal (symbol-name term) :string))
               (t (list :literal term :json))))
        (t (core:slugify (princ-to-string term)))))

(defun compile-joshua-goal-to-cartulary (env stmt)
  "Compile a Joshua goal statement into a Cartulary query clause AST.
Returns (values cartulary-clause n-ary-tail-spec) where n-ary-tail-spec is non-nil if post-unification of N-ary tail is needed."
  (let ((head (first stmt))
        (args (rest stmt)))
    (cond
      ((and (symbolp head) (string-equal (symbol-name head) "AND"))
       (values (cons :and (mapcar (lambda (sub)
                                    (compile-joshua-goal-to-cartulary env (normalize-statement sub)))
                                  args))
               nil))
      ((and (symbolp head) (string-equal (symbol-name head) "OR"))
       (values (cons :or (mapcar (lambda (sub)
                                   (compile-joshua-goal-to-cartulary env (normalize-statement sub)))
                                 args))
               nil))
      ((and (symbolp head) (string-equal (symbol-name head) "NOT"))
       (values (cons :not (mapcar (lambda (sub)
                                    (compile-joshua-goal-to-cartulary env (normalize-statement sub)))
                                  args))
               nil))
      (t
       (let ((pslug (note-pred-symbol env head))
             (arity (length args)))
         (cond
           ((= arity 0)
            (values (list :subject "joshua-world" :predicate pslug :object (list :literal t :boolean)) nil))
           ((= arity 1)
            (values (list :subject (compile-joshua-term-for-query env (first args))
                          :predicate pslug
                          :object (list :literal t :boolean))
                    nil))
           ((= arity 2)
            (values (list :subject (compile-joshua-term-for-query env (first args))
                          :predicate pslug
                          :object (compile-joshua-term-for-query env (second args) :object-p t))
                    nil))
           (t
            ;; N-ary (arity >= 3): query predicate + arg1, then unify tail vector in callback
            (values (list :subject (compile-joshua-term-for-query env (first args))
                          :predicate pslug
                          :object "?_nary_tail")
                    (rest args)))))))))

(defun project-cartulary-env-to-joshua (env q-env)
  "Convert Cartulary query binding alist ((?v . val) ...) into Joshua Lisp symbol/value alist."
  (loop for (vname . raw) in q-env
        unless (and (>= (length vname) 2) (char= (char vname 1) #\_))
          collect (cons vname
                        (cond ((and (stringp raw) (core:valid-qid-p raw))
                               (qid->joshua-symbol env raw))
                              (t raw)))))

(defun extract-fact-from-proof (proof)
  (when (and (consp proof) (consp (first proof)) (eq (first (first proof)) :fact))
    (second (first proof))))

(defun extract-backward-rule-from-proof (proof)
  (when (and (consp proof) (consp (first proof)) (eq (first (first proof)) :backward-rule))
    (second (first proof))))

;;; %ASK (continuation-passing unification: data -> backward rules -> questions)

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
             (new-cluster (core:make-cluster-instance
                           :layer-kind (core:cluster-layer-kind old-cluster)
                           :id cid
                           :description (core:cluster-description old-cluster)
                           :prefix (core:cluster-prefix old-cluster)
                           :gate-status (core:cluster-gate-status old-cluster)
                           :parent-revision-id (core:cluster-parent-revision-id old-cluster)
                           :imported-cluster-ids (copy-list (core:cluster-imported-cluster-ids old-cluster))
                           :version (1+ (core:cluster-version old-cluster))
                           :created-at (core:cluster-created-at old-cluster)))
             (new-snap (core:make-cluster-snapshot
                        :cluster new-cluster
                        :entities (if clear-database '() (core:snapshot-entities snap))
                        :facts (if clear-database '() (core:snapshot-facts snap))
                        :justifications (if clear-database '() (core:snapshot-justifications snap))
                        :schema-cards (core:snapshot-schema-cards snap)
                        :predicate-defs (core:snapshot-predicate-defs snap)
                        :anchors (if clear-database '() (core:snapshot-anchors snap))
                        :cq-resolutions (if clear-database '() (core:snapshot-cq-resolutions snap))
                        :alignments (if clear-database '() (core:snapshot-alignments snap))
                        :profiles (if clear-database '() (core:snapshot-profiles snap))
                        :derivations (if clear-database '() (core:snapshot-derivations snap))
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
