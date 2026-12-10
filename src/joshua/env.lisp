(in-package #:cartulary.joshua)

;;; Runtime environment, WITH-JOSHUA-KB context, symbol/slug codec, and predicate models.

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
         (arity (length arg-names))
         (model (make-joshua-predicate-model :name name
                                             :slug slug
                                             :arg-names (copy-list arg-names)
                                             :arity arity
                                             :mixins (copy-list mixins)
                                             :tms (if ltms-p :ltms :default)
                                             :no-variables-p (and no-vars-p t))))
    (if env
        (progn
          (setf (gethash slug (jenv-predicates env)) model
                (gethash slug (jenv-pred-slug->sym env)) name)
          ;; Persist predicate-def for non-binary arities (binary Joshua predicates may hold
          ;; either entities or literals, whereas Cartulary enforces strict value-kind on declared defs).
          (when (/= arity 2)
            (let ((existing (engine:with-read-state (state (jenv-kb env) (jenv-cluster-id env))
                              (engine:wm-predicate-def (engine:state-wm state) slug))))
              (unless existing
                (let* ((dt (if (<= arity 1) :boolean :json))
                       (spec (list :slug slug
                                   :cardinality :multi
                                   :value-kind :literal
                                   :literal-datatype dt
                                   :description (format nil "Joshua predicate (~A ~{~A~^ ~}) [~(~A~)]"
                                                        name arg-names (if ltms-p :ltms :default)))))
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
