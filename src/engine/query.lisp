(in-package #:cartulary.engine)

;;; Unified Multi-Triple ?var Query Engine (Wave B1)
;;; Continuation-passing core over wm-index (plus wm-imports when :include-imports t),
;;; index-aware dynamic join ordering, full Statice/Joshua filter vocabulary,
;;; virtual entity/schema predicates, lazy backward rule invocation, and proof trees.

(defvar *backward-rule-evaluator* nil
  "Hook bound by rules-declarative.lisp: (fn ctx subj pred obj stype env proof cont).")

(declaim (ftype function inferred-fact-p inverse-source-candidates make-inferred-inverse-fact))

;;; Query execution context

(defstruct (query-ctx (:conc-name qctx-) (:copier nil))
  (wm nil)
  (wms '() :type list) ; (cons wm imported-wms) when include-imports, else (list wm)
  (cluster-id "" :type string)
  (include-inferred t :type boolean)
  (include-subtypes t :type boolean)
  (include-imports nil :type boolean)
  (include-retracted nil :type boolean)
  (include-tombstoned nil :type boolean)
  (do-backward-rules t :type boolean)
  (collect-proofs nil :type boolean)
  ;; Tabling / cycle state for recursive :backward rules
  (backward-stack '() :type list)
  (backward-tables (make-hash-table :test 'equal))
  (backward-cyclic (make-hash-table :test 'equal))
  (rename-counter 0 :type fixnum))

(defun make-query-context (wm &key (include-inferred t) (include-subtypes t)
                                   (include-imports nil) (include-retracted nil)
                                   (include-tombstoned nil)
                                   (do-backward-rules t) (collect-proofs nil))
  (make-query-ctx
   :wm wm
   :wms (if include-imports
            (cons wm (wm-imported-indexes wm))
            (list wm))
   :cluster-id (wm-cluster-id wm)
   :include-inferred (and include-inferred t)
   :include-subtypes (and include-subtypes t)
   :include-imports (and include-imports t)
   :include-retracted (and include-retracted t)
   :include-tombstoned (and include-tombstoned t)
   :do-backward-rules (and do-backward-rules t)
   :collect-proofs (and collect-proofs t)))

;;; Logic variables, terms, and binding trail (persistent alist)

(defun logic-var-name (term)
  "If TERM is a ?-prefixed string or non-keyword symbol, return its canonical lowercase ?name; else NIL."
  (cond ((and (stringp term) (>= (length term) 2) (char= (char term 0) #\?))
         (string-downcase term))
        ((and (symbolp term) (not (null term)) (not (eq term t)) (not (keywordp term))
              (let ((name (symbol-name term)))
                (and (>= (length name) 2) (char= (char name 0) #\?))))
         (string-downcase (symbol-name term)))
        (t nil)))

(defun wildcard-token-p (term)
  (or (equal term "_")
      (and (symbolp term) (not (null term)) (not (eq term t))
           (string= (symbol-name term) "_"))))

(defun var-term-p (term)
  (and (consp term) (eq (first term) :var)))

(defun var-term-name (term) (second term))

(defun env-lookup (var-name env)
  "Look up VAR-NAME in binding alist ENV. → (values value bound-p)."
  (let ((cell (assoc var-name env :test #'string=)))
    (if cell
        (values (cdr cell) t)
        (values nil nil))))

(defun env-resolve (term env)
  "Resolve AST TERM under ENV. → (values value ground-p)."
  (cond ((eq term :wildcard) (values :wildcard nil))
        ((var-term-p term) (env-lookup (var-term-name term) env))
        (t (values term t))))

(defun values-equal-p (a b)
  (cond ((and (realp a) (realp b)) (= a b))
        ((and (stringp a) (stringp b)) (string= a b))
        ((or (hash-table-p a) (hash-table-p b)
             (and (vectorp a) (not (stringp a)))
             (and (vectorp b) (not (stringp b))))
         (and (eq (type-of a) (type-of b))
              (string= (json-string a) (json-string b))))
        (t (equal a b))))

(defun fact-object->binding-value (object)
  "Project a fact OBJECT-REF to its query binding value."
  (cond ((entity-object-p object) (object-qid object))
        ((absent-object-p object) :absent)
        ((literal-object-p object) (object-literal-value object))
        (t object)))

(defun binding-value->wire-value (value)
  "Convert a query binding value to a jzon-ready JSON value."
  (cond ((eq value :absent) (json-object "absent" t))
        ((eq value t) t)
        ((null value) nil)
        ((eq value 'null) 'null)
        ((stringp value) value)
        ((realp value) value)
        ((hash-table-p value) value)
        ((vectorp value) value)
        ((listp value) (coerce value 'vector))
        (t (wire-form value))))

(defun binding-value->object-ref (value wm &optional predicate)
  "Convert a ground binding VALUE into a valid Cartulary OBJECT-REF."
  (cond ((eq value :absent) (make-absent-object))
        ((and (consp value) (member (first value) '(:entity :literal :absent))) value)
        ((stringp value)
         (let ((pdef (and predicate (wm-predicate-def wm predicate))))
           (cond ((and pdef (eq (predicate-def-value-kind pdef) :literal))
                  (make-literal-object value (or (predicate-def-literal-datatype pdef) :string)))
                 ((valid-qid-p value) (make-entity-object value))
                 ((and pdef (eq (predicate-def-value-kind pdef) :entity) (valid-slug-p value))
                  (make-entity-object (make-qid (wm-cluster-id wm) value)))
                 (t (make-literal-object value :string)))))
        ((integerp value) (make-literal-object value :integer))
        ((realp value) (make-literal-object value :decimal))
        ((or (eq value t) (null value)) (make-literal-object value :boolean))
        (t (make-literal-object value :json))))

(defun unify-slot (pattern-term concrete-val env)
  "Unify parsed subject/predicate PATTERN-TERM with string CONCRETE-VAL under ENV.
→ (values new-env matched-p)."
  (cond ((eq pattern-term :wildcard) (values env t))
        ((var-term-p pattern-term)
         (let ((vname (var-term-name pattern-term)))
           (multiple-value-bind (existing bound-p) (env-lookup vname env)
             (if bound-p
                 (if (values-equal-p existing concrete-val)
                     (values env t)
                     (values nil nil))
                 (values (acons vname concrete-val env) t)))))
        (t (if (values-equal-p pattern-term concrete-val)
               (values env t)
               (values nil nil)))))

(defun unify-object-slot (pattern-term fact-object env)
  "Unify parsed object PATTERN-TERM with FACT-OBJECT (an object-ref) under ENV.
→ (values new-env matched-p)."
  (let ((concrete (fact-object->binding-value fact-object)))
    (cond ((eq pattern-term :wildcard) (values env t))
          ((var-term-p pattern-term)
           (let ((vname (var-term-name pattern-term)))
             (multiple-value-bind (existing bound-p) (env-lookup vname env)
               (if bound-p
                   (if (values-equal-p existing concrete)
                       (values env t)
                       (values nil nil))
                   (values (acons vname concrete env) t)))))
          ((and (consp pattern-term) (eq (first pattern-term) :entity-const))
           (if (and (entity-object-p fact-object) (string= (second pattern-term) (object-qid fact-object)))
               (values env t)
               (values nil nil)))
          ((and (consp pattern-term) (eq (first pattern-term) :literal-const))
           (if (and (literal-object-p fact-object)
                    (values-equal-p (second pattern-term) (object-literal-value fact-object)))
               (values env t)
               (values nil nil)))
          ((and (consp pattern-term) (eq (first pattern-term) :absent-const))
           (if (absent-object-p fact-object)
               (values env t)
               (values nil nil)))
          ((and (consp pattern-term) (eq (first pattern-term) :flex-string))
           ;; Bare string matches either its resolved entity QID or the exact string literal.
           (let ((raw (second pattern-term))
                 (qid (third pattern-term)))
             (if (or (and (entity-object-p fact-object) qid (string= qid (object-qid fact-object)))
                     (and (literal-object-p fact-object) (stringp (object-literal-value fact-object))
                          (string= raw (object-literal-value fact-object))))
                 (values env t)
                 (values nil nil))))
          (t (if (values-equal-p pattern-term concrete)
                 (values env t)
                 (values nil nil))))))

;;; Clause AST parsing (JSON hash-tables or Lisp plists)

(defun ast-get (obj key &optional default)
  (cond ((hash-table-p obj)
         (multiple-value-bind (val present) (gethash (kebab->snake key) obj)
           (if present val default)))
        ((and (consp obj) (keywordp (first obj)))
         (getf obj key default))
        (t default)))

(defun ast-present-p (obj key)
  (cond ((hash-table-p obj) (nth-value 1 (gethash (kebab->snake key) obj)))
        ((and (consp obj) (keywordp (first obj)))
         (not (null (get-properties obj (list key)))))
        (t nil)))

(defun parse-subject-term (raw present cluster-id)
  (cond ((or (not present) (null raw) (json-null-p raw) (wildcard-token-p raw)) :wildcard)
        ((logic-var-name raw) (list :var (logic-var-name raw)))
        ((stringp raw) (resolve-ref raw cluster-id :field "subject"))
        (t (invalid "subject" "Invalid subject term ~S." raw))))

(defun parse-predicate-term (raw present)
  (cond ((or (not present) (null raw) (json-null-p raw) (wildcard-token-p raw)) :wildcard)
        ((logic-var-name raw) (list :var (logic-var-name raw)))
        ((stringp raw) (check-slug raw :field "predicate"))
        (t (invalid "predicate" "Invalid predicate term ~S." raw))))

(defun parse-object-term (raw present cluster-id)
  (cond ((not present) :wildcard)
        ((wildcard-token-p raw) :wildcard)
        ((logic-var-name raw) (list :var (logic-var-name raw)))
        ((and (consp raw) (eq (first raw) :entity))
         (let ((target (second raw)))
           (cond ((logic-var-name target) (list :var (logic-var-name target)))
                 ((wildcard-token-p target) :wildcard)
                 (t (list :entity-const (resolve-ref target cluster-id :field "object.entity"))))))
        ((and (consp raw) (eq (first raw) :literal))
         (list :literal-const (second raw)))
        ((and (consp raw) (eq (first raw) :absent))
         (list :absent-const))
        ((hash-table-p raw)
         (cond ((nth-value 1 (gethash "entity" raw))
                (let ((target (gethash "entity" raw)))
                  (cond ((logic-var-name target) (list :var (logic-var-name target)))
                        ((wildcard-token-p target) :wildcard)
                        (t (list :entity-const (resolve-ref target cluster-id :field "object.entity"))))))
               ((nth-value 1 (gethash "literal" raw))
                (list :literal-const (gethash "literal" raw)))
               ((eq t (gethash "absent" raw))
                (list :absent-const))
               (t (invalid "object" "Object ref must be {entity}, {literal}, {absent:true}, a ?var, or literal."))))
        ((stringp raw)
         (let ((resolved (ignore-errors (resolve-ref raw cluster-id :field "object"))))
           (list :flex-string raw resolved)))
        ((json-null-p raw) (list :literal-const 'null))
        ((or (realp raw) (eq raw t) (null raw))
         (list :literal-const raw))
        (t (list :literal-const raw))))

(alexandria:define-constant +filter-ops+
    '("=" "!=" "<" "<=" ">" ">=" "string-equal" "contains" "contains-exact" "prefix" "prefix-exact"
      "present" "absent" "missing")
  :test #'equal)

(defun normalize-filter-op (op)
  (let* ((s (cond ((stringp op) (string-downcase op))
                  ((symbolp op) (string-downcase (symbol-name op)))
                  (t (invalid "op" "Filter operator must be a string, got ~S." op))))
         (canon (cond ((string= s "eq") "=")
                      ((or (string= s "neq") (string= s "not-equal")) "!=")
                      (t s))))
    (unless (member canon +filter-ops+ :test #'string=)
      (invalid "op" "Unknown filter operator ~S; expected one of ~{~A~^, ~}." op +filter-ops+))
    canon))

(defun parse-filter-spec (spec cluster-id)
  (let* ((var-raw (ast-get spec :var))
         (vname (or (logic-var-name var-raw)
                    (invalid "filter.var" "Filter requires a ?variable, got ~S." var-raw)))
         (op (normalize-filter-op (ast-get spec :op)))
         (pred-raw (ast-get spec :predicate))
         (pred (when (and pred-raw (not (json-null-p pred-raw)))
                 (check-slug pred-raw :field "filter.predicate")))
         (val-present (ast-present-p spec :value))
         (val-raw (ast-get spec :value))
         (val (cond ((not val-present) nil)
                    ((logic-var-name val-raw) (list :var (logic-var-name val-raw)))
                    ((and (hash-table-p val-raw) (nth-value 1 (gethash "entity" val-raw)))
                     (resolve-ref (gethash "entity" val-raw) cluster-id :field "filter.value"))
                    ((and (hash-table-p val-raw) (nth-value 1 (gethash "literal" val-raw)))
                     (gethash "literal" val-raw))
                    ((and (hash-table-p val-raw) (eq t (gethash "absent" val-raw)))
                     :absent)
                    (t val-raw))))
    (list :filter vname op val val-present pred)))

(defun parse-clause-list (raw cluster-id)
  (let ((items (as-item-list raw :field "clauses"
                             :error-message (format nil "Expected a clause or array of clauses, got ~S." raw))))
    (mapcar (lambda (item) (parse-query-clause item cluster-id)) items)))

(defun parse-query-clause (raw cluster-id)
  "Compile a JSON or plist clause AST into an internal normalized S-expression."
  (cond
    ;; Vector of clauses -> implicit AND
    ((and (vectorp raw) (not (stringp raw)))
     (list :and (parse-clause-list raw cluster-id)))
    ;; List of clauses (not starting with a keyword) -> implicit AND
    ((and (consp raw) (not (keywordp (first raw))))
     (list :and (parse-clause-list raw cluster-id)))
    ;; Compound Lisp S-expr shorthand: (:and c1 c2 ...), (:or ...), (:not ...), (:optional ...)
    ((and (consp raw) (member (first raw) '(:and :or :not :optional))
          (not (and (rest raw) (keywordp (second raw)))))
     (let ((op (first raw))
           (args (if (and (= 1 (length (rest raw)))
                          (or (and (vectorp (second raw)) (not (stringp (second raw))))
                              (and (consp (second raw)) (not (keywordp (first (second raw)))))))
                     (second raw)
                     (rest raw))))
       (list op (parse-clause-list args cluster-id))))
    ;; JSON object or keyword plist
    ((or (hash-table-p raw) (and (consp raw) (keywordp (first raw))))
     (cond
       ((ast-present-p raw :and)
        (list :and (parse-clause-list (ast-get raw :and) cluster-id)))
       ((ast-present-p raw :or)
        (let ((branches (parse-clause-list (ast-get raw :or) cluster-id)))
          (when (null branches) (invalid "or" "OR clause requires at least one branch."))
          (list :or branches)))
       ((ast-present-p raw :not)
        (let ((subs (parse-clause-list (ast-get raw :not) cluster-id)))
          (when (null subs) (invalid "not" "NOT clause requires at least one inner clause."))
          (list :not subs)))
       ((ast-present-p raw :optional)
        (let ((subs (parse-clause-list (ast-get raw :optional) cluster-id)))
          (when (null subs) (invalid "optional" "OPTIONAL clause requires at least one inner clause."))
          (list :optional subs)))
       ((ast-present-p raw :filter)
        (parse-filter-spec (ast-get raw :filter) cluster-id))
       ((and (ast-present-p raw :op) (ast-present-p raw :var))
        (parse-filter-spec raw cluster-id))
       ((ast-present-p raw :type)
        (let* ((spec (ast-get raw :type))
               (vname (or (logic-var-name (ast-get spec :var))
                          (invalid "type.var" "type clause requires a ?variable.")))
               (tslug (check-slug (ast-get spec :type) :field "type.type"))
               (sub-present (ast-present-p spec :include-subtypes))
               (sub-val (ast-get spec :include-subtypes t)))
          (list :type vname tslug (if sub-present (and sub-val t) :default))))
       ((ast-present-p raw :meta-kind)
        (let* ((spec (ast-get raw :meta-kind))
               (vname (or (logic-var-name (ast-get spec :var))
                          (invalid "meta_kind.var" "meta_kind clause requires a ?variable.")))
               (mk (as-vocab 'meta-kind (ast-get spec :meta-kind) "meta_kind.meta_kind")))
          (list :meta-kind vname mk)))
       ((ast-present-p raw :absent)
        (let* ((spec (ast-get raw :absent))
               (subj (parse-subject-term (ast-get spec :subject) (ast-present-p spec :subject) cluster-id))
               (pred (parse-predicate-term (ast-get spec :predicate) (ast-present-p spec :predicate))))
          (list :absent subj pred)))
       ((or (ast-present-p raw :subject) (ast-present-p raw :predicate)
            (ast-present-p raw :object) (ast-present-p raw :subject-type))
        (let ((subj (parse-subject-term (ast-get raw :subject) (ast-present-p raw :subject) cluster-id))
              (pred (parse-predicate-term (ast-get raw :predicate) (ast-present-p raw :predicate)))
              (obj (parse-object-term (ast-get raw :object) (ast-present-p raw :object) cluster-id))
              (stype (alexandria:when-let ((st (ast-get raw :subject-type)))
                       (unless (json-null-p st) (check-slug st :field "subject_type")))))
          (list :triple subj pred obj stype)))
       (t (invalid "clauses" "Unrecognized query clause ~S." raw))))
    (t (invalid "clauses" "Invalid query clause ~S." raw))))

(defun collect-clause-vars (clause)
  "Return deduplicated list of ?var names referenced anywhere in compiled CLAUSE."
  (let ((vars '()))
    (labels ((note-term (term)
               (when (var-term-p term)
                 (pushnew (var-term-name term) vars :test #'string=)))
             (walk (c)
               (ecase (first c)
                 ((:and :or :not :optional)
                  (dolist (sub (second c)) (walk sub)))
                 (:triple
                  (note-term (second c))
                  (note-term (third c))
                  (note-term (fourth c)))
                 (:filter
                  (pushnew (second c) vars :test #'string=)
                  (note-term (fourth c)))
                 (:type (pushnew (second c) vars :test #'string=))
                 (:meta-kind (pushnew (second c) vars :test #'string=))
                 (:absent
                  (note-term (second c))
                  (note-term (third c))))))
      (walk clause)
      (nreverse vars))))

;;; Working-memory helpers across local + imported WMs

(defun qctx-entity (ctx qid)
  (or (wm-entity (qctx-wm ctx) qid)
      (loop for w in (rest (qctx-wms ctx))
            for e = (gethash qid (wm-entities w))
            when e return e)))

(defun qctx-entity-visible-p (ctx qid)
  (or (qctx-include-tombstoned ctx)
      (let ((entity (qctx-entity ctx qid)))
        (or (null entity) (not (entity-tombstoned-p entity))))))

(defun qctx-type-descendants (ctx type-slug include-subtypes)
  (if (not include-subtypes)
      (list type-slug)
      (remove-duplicates
       (loop for w in (qctx-wms ctx)
             append (wm-type-descendants w type-slug))
       :test #'string=)))

(defun qctx-entities-of-type (ctx type-slug include-subtypes)
  (let ((seen (make-hash-table :test 'equal))
        (out '()))
    (dolist (w (qctx-wms ctx))
      (dolist (e (wm-entities-of-type w type-slug
                                      :include-subtypes include-subtypes
                                      :include-tombstoned (qctx-include-tombstoned ctx)))
        (unless (gethash (entity-qid e) seen)
          (setf (gethash (entity-qid e) seen) t)
          (push e out))))
    (sort out #'string< :key #'entity-qid)))

(defun qctx-entities-of-meta-kind (ctx meta-kind)
  (let ((seen (make-hash-table :test 'equal))
        (out '()))
    (dolist (w (qctx-wms ctx))
      (dolist (e (wm-entities-of-meta-kind w meta-kind
                                           :include-tombstoned (qctx-include-tombstoned ctx)))
        (unless (gethash (entity-qid e) seen)
          (setf (gethash (entity-qid e) seen) t)
          (push e out))))
    (sort out #'string< :key #'entity-qid)))

(defun fact-subject-matches-types-p (ctx subject types)
  (or (null types)
      (let ((entity (qctx-entity ctx subject)))
        (and entity (member (entity-type-slug entity) types :test #'equal)))))

(defun wm-triple-candidates (wm subj-val subj-ground pred-val pred-ground obj-val obj-ground)
  "Select narrowest live fact bucket from WM given ground/unbound slots."
  (let ((obj-qid (when obj-ground
                   (cond ((stringp obj-val) (and (valid-qid-p obj-val) obj-val))
                         ((and (consp obj-val) (eq (first obj-val) :entity-const)) (second obj-val))
                         ((and (consp obj-val) (eq (first obj-val) :flex-string)) (third obj-val))
                         (t nil)))))
    (cond ((and subj-ground pred-ground)
           (wm-facts-about wm subj-val pred-val))
          (subj-ground
           (wm-facts-about wm subj-val))
          (obj-qid
           (wm-facts-referencing wm obj-qid))
          (pred-ground
           (wm-facts-with-predicate wm pred-val))
          (t
           (wm-live-facts wm)))))

(defun estimate-triple-cost (ctx subj pred obj env)
  (multiple-value-bind (sv sg) (env-resolve subj env)
    (multiple-value-bind (pv pg) (env-resolve pred env)
      (multiple-value-bind (ov og) (env-resolve obj env)
        (let ((count 0))
          (dolist (w (qctx-wms ctx))
            (incf count (length (wm-triple-candidates w sv sg pv pg ov og))))
          (when (and (qctx-include-inferred ctx) (qctx-do-backward-rules ctx) pg
                     (wm-backward-rules-for (qctx-wm ctx) pv))
            (incf count 25))
          count)))))

(defun estimate-clause-cost (clause env ctx)
  "Index-aware selectivity cost for dynamic join ordering in AND conjunctions."
  (ecase (first clause)
    (:filter
     (destructuring-bind (tag vname op val val-present pred) clause
       (declare (ignore tag pred))
       (let ((v-bound (nth-value 1 (env-lookup vname env)))
             (val-ready (or (not val-present)
                            (not (var-term-p val))
                            (nth-value 1 (env-lookup (var-term-name val) env)))))
         (cond ((string= op "missing")
                ;; Run missing checks after positive/optional clauses.
                (if v-bound 0 500000))
               ((and v-bound val-ready) 0)
               (t 500000)))))
    (:triple
     (estimate-triple-cost ctx (second clause) (third clause) (fourth clause) env))
    (:type
     (let ((vname (second clause))
           (tslug (third clause))
           (sub (fourth clause)))
       (if (nth-value 1 (env-lookup vname env))
           1
           (length (qctx-entities-of-type ctx tslug (if (eq sub :default) (qctx-include-subtypes ctx) sub))))))
    (:meta-kind
     (let ((vname (second clause))
           (mk (third clause)))
       (if (nth-value 1 (env-lookup vname env))
           1
           (length (qctx-entities-of-meta-kind ctx mk)))))
    (:absent
     (multiple-value-bind (sv sg) (env-resolve (second clause) env)
       (multiple-value-bind (pv pg) (env-resolve (third clause) env)
         (let ((count 0))
           (dolist (w (qctx-wms ctx))
             (incf count (length (wm-triple-candidates w sv sg pv pg nil nil))))
           count))))
    (:and
     (if (null (second clause))
         0
         (reduce #'min (mapcar (lambda (sub) (estimate-clause-cost sub env ctx)) (second clause)))))
    (:or
     (+ 500 (reduce #'+ (mapcar (lambda (sub) (estimate-clause-cost sub env ctx)) (second clause)))))
    (:optional 100000)
    (:not 1000000)))

;;; Filter evaluation (13 Statice/Joshua operators)

(defun eval-scalar-op (op actual target)
  (cond
    ((string= op "=") (values-equal-p actual target))
    ((string= op "!=") (not (values-equal-p actual target)))
    ((string= op "<")
     (cond ((and (realp actual) (realp target)) (< actual target))
           ((and (stringp actual) (stringp target)) (not (null (string< actual target))))
           (t nil)))
    ((string= op "<=")
     (cond ((and (realp actual) (realp target)) (<= actual target))
           ((and (stringp actual) (stringp target)) (not (null (string<= actual target))))
           (t nil)))
    ((string= op ">")
     (cond ((and (realp actual) (realp target)) (> actual target))
           ((and (stringp actual) (stringp target)) (not (null (string> actual target))))
           (t nil)))
    ((string= op ">=")
     (cond ((and (realp actual) (realp target)) (>= actual target))
           ((and (stringp actual) (stringp target)) (not (null (string>= actual target))))
           (t nil)))
    ((string= op "string-equal")
     (and (stringp actual) (stringp target)
          (not (null (string-equal actual target)))))
    ((string= op "contains")
     (and (stringp actual) (stringp target)
          (not (null (search target actual :test #'char-equal)))))
    ((string= op "contains-exact")
     (and (stringp actual) (stringp target)
          (not (null (search target actual :test #'char=)))))
    ((string= op "prefix")
     (and (stringp actual) (stringp target)
          (<= (length target) (length actual))
          (string-equal target actual :end2 (length target))))
    ((string= op "prefix-exact")
     (and (stringp actual) (stringp target)
          (<= (length target) (length actual))
          (string= target actual :end2 (length target))))
    (t nil)))

(defun qctx-entity-predicate-facts (ctx qid predicate)
  (loop for w in (qctx-wms ctx)
        append (wm-facts-about w qid predicate)))

(defun eval-filter-clause (ctx clause env)
  (destructuring-bind (tag vname op val-spec val-present pred) clause
    (declare (ignore tag val-present))
    (multiple-value-bind (val bound-p) (env-lookup vname env)
      (let ((target (if (var-term-p val-spec)
                        (multiple-value-bind (tv tb) (env-lookup (var-term-name val-spec) env)
                          (unless tb (return-from eval-filter-clause nil))
                          tv)
                        val-spec)))
        (if pred
            ;; Entity-attribute predicate filter (Statice-style)
            (when (and bound-p (stringp val))
              (let* ((facts (qctx-entity-predicate-facts ctx val pred))
                     (absent-p (some (lambda (f) (absent-object-p (fact-object f))) facts))
                     (positives (remove-if (lambda (f) (absent-object-p (fact-object f))) facts)))
                (cond ((string= op "present") (not (null positives)))
                      ((string= op "absent") (and absent-p t))
                      ((string= op "missing") (null facts))
                      ((string= op "!=")
                       (and positives
                            (notany (lambda (f) (values-equal-p (fact-object->binding-value (fact-object f)) target))
                                    positives)))
                      (t (some (lambda (f)
                                 (eval-scalar-op op (fact-object->binding-value (fact-object f)) target))
                               positives)))))
            ;; Value filter directly on bound variable
            (cond ((string= op "present")
                   (and bound-p (not (eq val :absent)) (not (json-null-p val))))
                  ((string= op "absent")
                   (and bound-p (eq val :absent)))
                  ((string= op "missing")
                   (not bound-p))
                  ((not bound-p) nil)
                  ((eq val :absent) nil)
                  (t (eval-scalar-op op val target))))))))

;;; Continuation-passing clause evaluation

(defun eval-triple-clause (ctx subj pred obj stype env proof cont)
  (multiple-value-bind (sv sg) (env-resolve subj env)
    (multiple-value-bind (pv pg) (env-resolve pred env)
      (multiple-value-bind (ov og) (env-resolve obj env)
        (let* ((types (when stype (qctx-type-descendants ctx stype (qctx-include-subtypes ctx))))
               (seen-triples (make-hash-table :test 'equal))
               (seen-fact-ids (make-hash-table :test 'equal))
               (collect-p (qctx-collect-proofs ctx)))
          (flet ((emit-fact (fact proof-step &optional dedup-by-id)
                   (when (and (qctx-entity-visible-p ctx (fact-subject fact))
                              (or (not (entity-object-p (fact-object fact)))
                                  (qctx-entity-visible-p ctx (object-qid (fact-object fact))))
                              (fact-subject-matches-types-p ctx (fact-subject fact) types))
                     (multiple-value-bind (e1 m1) (unify-slot subj (fact-subject fact) env)
                       (when m1
                         (multiple-value-bind (e2 m2) (unify-slot pred (fact-predicate fact) e1)
                           (when m2
                             (multiple-value-bind (e3 m3) (unify-object-slot obj (fact-object fact) e2)
                               (when m3
                                 (let ((fid (fact-id fact))
                                       (tkey (list (fact-subject fact) (fact-predicate fact)
                                                   (fact-object-key fact))))
                                   (if dedup-by-id
                                       (unless (gethash fid seen-fact-ids)
                                         (setf (gethash fid seen-fact-ids) t)
                                         (funcall cont e3 (if collect-p (cons proof-step proof) proof)))
                                       (unless (gethash tkey seen-triples)
                                         (setf (gethash tkey seen-triples) t
                                               (gethash fid seen-fact-ids) t)
                                         (funcall cont e3 (if collect-p (cons proof-step proof) proof))))))))))))))
            ;; 1. Stored & materialized live facts across active WMs
            (dolist (w (qctx-wms ctx))
              (dolist (fact (wm-triple-candidates w sv sg pv pg ov og))
                (when (or (qctx-include-inferred ctx) (not (inferred-fact-p w fact)))
                  (emit-fact fact (list :fact fact))))
              ;; Non-live facts if include-retracted
              (when (qctx-include-retracted ctx)
                (dolist (fact (wm-non-live-facts w))
                  (when (or (qctx-include-inferred ctx) (not (inferred-fact-p w fact)))
                    (emit-fact fact (list :fact fact) t))))
              ;; 2. Synthesized inverse-predicate facts when include-inferred
              (when (and (qctx-include-inferred ctx)
                         (plusp (hash-table-count (wm-inverse-predicates w))))
                (let* ((obj-ref (cond ((and og (stringp ov) (valid-qid-p ov)) (make-entity-object ov))
                                      ((and og (consp ov) (eq (first ov) :entity-const)) (make-entity-object (second ov)))
                                      ((and og (consp ov) (eq (first ov) :flex-string) (third ov))
                                       (make-entity-object (third ov)))
                                      (t nil)))
                       (inv-sources (inverse-source-candidates w (and sg sv) (and pg pv) obj-ref)))
                  (dolist (source inv-sources)
                    (alexandria:when-let ((inv-subj (object-qid (fact-object source))))
                      (let ((inverses (if pg
                                          (when (member pv (wm-predicate-inverses w (fact-predicate source)) :test #'string=)
                                            (list pv))
                                          (wm-predicate-inverses w (fact-predicate source)))))
                        (dolist (inv-pred inverses)
                          (let ((inv-fact (make-inferred-inverse-fact source inv-pred)))
                            (emit-fact inv-fact (list :inverse inv-fact source))))))))))
            ;; 3. Lazy :backward rules when include-inferred & do-backward-rules
            (when (and (qctx-include-inferred ctx)
                       (qctx-do-backward-rules ctx)
                       *backward-rule-evaluator*)
              (funcall *backward-rule-evaluator*
                       ctx subj pred obj stype env proof
                       (lambda (new-env new-proof derived-triple)
                         (let ((tkey (list (first derived-triple) (second derived-triple)
                                           (object-ref-key (third derived-triple)))))
                           (unless (gethash tkey seen-triples)
                             (setf (gethash tkey seen-triples) t)
                             (funcall cont new-env new-proof))))))))))))

(defun eval-and-clauses (ctx clauses env proof cont)
  (cond
    ((null clauses)
     (funcall cont env proof))
    ((null (rest clauses))
     (eval-clause ctx (first clauses) env proof cont))
    (t
     ;; Dynamically pick the most selective remaining clause under current ENV.
     (let ((best (first clauses))
           (best-cost (estimate-clause-cost (first clauses) env ctx)))
       (dolist (c (rest clauses))
         (let ((cost (estimate-clause-cost c env ctx)))
           (when (< cost best-cost)
             (setf best c best-cost cost))))
       (let ((remaining (remove best clauses :test #'eq :count 1)))
         (eval-clause ctx best env proof
                      (lambda (next-env next-proof)
                        (eval-and-clauses ctx remaining next-env next-proof cont))))))))

(defun eval-clause (ctx clause env proof cont)
  (ecase (first clause)
    (:and
     (eval-and-clauses ctx (second clause) env proof cont))
    (:or
     (dolist (branch (second clause))
       (eval-clause ctx branch env proof cont)))
    (:not
     (let ((matched nil))
       (block neg-check
         (eval-and-clauses ctx (second clause) env proof
                           (lambda (e p)
                             (declare (ignore e p))
                             (setf matched t)
                             (return-from neg-check))))
       (unless matched
         (funcall cont env proof))))
    (:optional
     (let ((matched nil))
       (eval-and-clauses ctx (second clause) env proof
                         (lambda (next-env next-proof)
                           (setf matched t)
                           (funcall cont next-env next-proof)))
       (unless matched
         (funcall cont env proof))))
    (:filter
     (when (eval-filter-clause ctx clause env)
       (funcall cont env proof)))
    (:type
     (destructuring-bind (tag vname tslug sub-spec) clause
       (declare (ignore tag))
       (let ((inc-sub (if (eq sub-spec :default) (qctx-include-subtypes ctx) sub-spec)))
         (multiple-value-bind (val bound-p) (env-lookup vname env)
           (if bound-p
               (when (and (stringp val) (qctx-entity-visible-p ctx val))
                 (let ((types (qctx-type-descendants ctx tslug inc-sub))
                       (entity (qctx-entity ctx val)))
                   (when (and entity (member (entity-type-slug entity) types :test #'equal))
                     (funcall cont env proof))))
               (dolist (entity (qctx-entities-of-type ctx tslug inc-sub))
                 (funcall cont (acons vname (entity-qid entity) env) proof)))))))
    (:meta-kind
     (destructuring-bind (tag vname mk) clause
       (declare (ignore tag))
       (multiple-value-bind (val bound-p) (env-lookup vname env)
         (if bound-p
             (when (and (stringp val) (qctx-entity-visible-p ctx val))
               (let ((entity (qctx-entity ctx val)))
                 (when (and entity (eq (entity-meta-kind entity) mk))
                   (funcall cont env proof))))
             (dolist (entity (qctx-entities-of-meta-kind ctx mk))
               (funcall cont (acons vname (entity-qid entity) env) proof))))))
    (:absent
     (eval-triple-clause ctx (second clause) (third clause) '(:absent-const) nil env proof cont))
    (:triple
     (eval-triple-clause ctx (second clause) (third clause) (fourth clause) (fifth clause) env proof cont))))

;;; Proof serialization

(defun walk-proof-steps (steps fn)
  "Recursively walk proof STEPS (descending into :backward-rule sub-proofs), calling FN on each step."
  (dolist (step steps)
    (when (consp step)
      (funcall fn step)
      (when (eq (first step) :backward-rule)
        (walk-proof-steps (sixth step) fn)))))

(defun proof-collect-fact-ids (steps table)
  (walk-proof-steps
   steps
   (lambda (step)
     (case (first step)
       (:fact (setf (gethash (fact-id (second step)) table) t))
       (:inverse (setf (gethash (fact-id (third step)) table) t))))))

(defun proof-collect-facts (steps table)
  (walk-proof-steps
   steps
   (lambda (step)
     (case (first step)
       ((:fact :inverse)
        (let ((f (second step)))
          (setf (gethash (fact-id f) table) f)))))))

(defun proof-step->json (step)
  (ecase (first step)
    (:fact
     (let ((f (second step)))
       (json-object "kind" "fact"
                    "fact_id" (fact-id f)
                    "subject" (fact-subject f)
                    "predicate" (fact-predicate f)
                    "object" (encode-field-value :object-ref (fact-object f)))))
    (:inverse
     (let ((inv (second step))
           (src (third step)))
       (json-object "kind" "inverse"
                    "fact_id" (fact-id inv)
                    "rule" "inverse-predicate"
                    "source_fact_id" (fact-id src)
                    "subject" (fact-subject inv)
                    "predicate" (fact-predicate inv)
                    "object" (encode-field-value :object-ref (fact-object inv)))))
    (:backward-rule
     (destructuring-bind (tag rule-name subj pred obj-ref sub-steps) step
       (declare (ignore tag))
       (json-object "kind" "backward-rule"
                    "rule" rule-name
                    "subject" subj
                    "predicate" pred
                    "object" (encode-field-value :object-ref obj-ref)
                    "antecedents" (map 'vector #'proof-step->json (reverse sub-steps)))))))

(defun proof->json (proof-steps)
  (let ((fids (make-hash-table :test 'equal))
        (ordered (reverse proof-steps)))
    (proof-collect-fact-ids ordered fids)
    (json-object "fact_ids" (coerce (sort (alexandria:hash-table-keys fids) #'string<) 'vector)
                 "steps" (map 'vector #'proof-step->json ordered))))

;;; Ordering, projection, and eager query wrapper

(defun parse-order-by (order-by)
  "Parse ORDER-BY into a list of (var-name . :asc|:desc)."
  (let ((items (as-item-list order-by :field "order_by" :allow-string t
                             :error-message (format nil "Invalid order_by ~S." order-by))))
    (mapcar (lambda (item)
              (cond ((or (stringp item) (symbolp item))
                     (let ((v (logic-var-name item)))
                       (unless v (invalid "order_by" "~S is not a ?variable." item))
                       (cons v :asc)))
                    ((or (hash-table-p item) (and (consp item) (keywordp (first item))))
                     (let* ((v (logic-var-name (ast-get item :var)))
                            (dir-raw (ast-get item :direction "asc"))
                            (dir-str (if (symbolp dir-raw) (string-downcase (symbol-name dir-raw)) (string-downcase dir-raw))))
                       (unless v (invalid "order_by" "order_by entry requires a ?var."))
                       (cons v (cond ((member dir-str '("asc" "ascending") :test #'string=) :asc)
                                     ((member dir-str '("desc" "descending") :test #'string=) :desc)
                                     (t (invalid "order_by" "Unknown sort direction ~S." dir-raw))))))
                    ((and (consp item) (= 2 (length item)))
                     (let* ((v (logic-var-name (first item)))
                            (d (second item)))
                       (unless v (invalid "order_by" "~S is not a ?variable." (first item)))
                       (cons v (if (member d '(:desc :descending)) :desc :asc))))
                    (t (invalid "order_by" "Invalid order_by item ~S." item))))
            items)))

(defun compare-binding-values (a a-bound b b-bound)
  "Three-way comparison returning -1, 0, or 1. Unbound/null sorts after bound values."
  (cond ((and (not a-bound) (not b-bound)) 0)
        ((not a-bound) 1)
        ((not b-bound) -1)
        ((and (realp a) (realp b))
         (cond ((< a b) -1) ((> a b) 1) (t 0)))
        ((and (stringp a) (stringp b))
         (cond ((string< a b) -1) ((string> a b) 1) (t 0)))
        (t
         (let ((sa (json-string (binding-value->wire-value a)))
               (sb (json-string (binding-value->wire-value b))))
           (cond ((string< sa sb) -1) ((string> sa sb) 1) (t 0))))))

(defun compare-query-rows (r1 r2 order-specs)
  (let ((e1 (first r1)) (k1 (second r1))
        (e2 (first r2)) (k2 (second r2)))
    (dolist (spec order-specs (string< k1 k2))
      (let ((var (car spec))
            (dir (cdr spec)))
        (multiple-value-bind (v1 b1) (env-lookup var e1)
          (multiple-value-bind (v2 b2) (env-lookup var e2)
            (let ((cmp (compare-binding-values v1 b1 v2 b2)))
              (unless (zerop cmp)
                (return-from compare-query-rows
                  (if (eq dir :desc) (> cmp 0) (< cmp 0)))))))))))

(defun project-env-json (env select-vars)
  (let ((obj (json-object)))
    (dolist (v select-vars obj)
      (multiple-value-bind (val bound-p) (env-lookup v env)
        (when bound-p
          (setf (gethash v obj) (binding-value->wire-value val)))))))

;;; Protocol methods: ask-continuations and query

(defmethod ask-continuations ((kb knowledge-base) (cluster string) goal continuation
                              &rest arguments &key include-inferred include-subtypes include-imports
                                                   do-backward-rules include-retracted include-tombstoned)
  (declare (ignore include-inferred include-subtypes include-imports do-backward-rules
                   include-retracted include-tombstoned))
  (apply #'ask-continuations kb (find-cluster kb cluster) goal continuation arguments))

(defmethod ask-continuations ((kb knowledge-base) (cluster cluster) goal continuation
                              &key (include-inferred t) (include-subtypes t)
                                   (include-imports nil) (do-backward-rules t)
                                   (include-retracted nil) (include-tombstoned nil))
  (with-cluster-lock (kb (cluster-id cluster))
    (let* ((state (ensure-cluster-state kb (cluster-id cluster)))
           (wm (state-wm state))
           (compiled (parse-query-clause goal (cluster-id cluster)))
           (ctx (make-query-context wm
                                    :include-inferred include-inferred
                                    :include-subtypes include-subtypes
                                    :include-imports include-imports
                                    :include-retracted include-retracted
                                    :include-tombstoned include-tombstoned
                                    :do-backward-rules do-backward-rules
                                    :collect-proofs t)))
      (eval-clause ctx compiled '() '() continuation))))

(defmethod query ((kb knowledge-base) (cluster string)
                  &rest arguments &key clauses where select order-by limit offset count-only
                                       include-inferred include-subtypes include-imports
                                       include-proofs do-backward-rules include-tombstoned)
  (declare (ignore clauses where select order-by limit offset count-only
                   include-inferred include-subtypes include-imports include-proofs
                   do-backward-rules include-tombstoned))
  (apply #'query kb (find-cluster kb cluster) arguments))

(defun run-query-clauses (wm goal select-vars
                          &key order-specs limit (offset 0) count-only
                               (include-inferred t) (include-subtypes t) (include-imports nil)
                               (include-retracted nil) (include-tombstoned nil)
                               (include-proofs nil) (do-backward-rules t) collect-facts-p)
  "Evaluate compiled GOAL over WM and return (values bindings total collected-facts).
Used by both QUERY and multi-clause ASK."
  (let* ((ctx (make-query-context wm
                                  :include-inferred include-inferred
                                  :include-subtypes include-subtypes
                                  :include-imports include-imports
                                  :include-retracted include-retracted
                                  :include-tombstoned include-tombstoned
                                  :do-backward-rules do-backward-rules
                                  :collect-proofs (or include-proofs collect-facts-p)))
         (seen (make-hash-table :test 'equal))
         (fact-table (when collect-facts-p (make-hash-table :test 'equal)))
         (rows '()))
    (eval-clause ctx goal '() '()
                 (lambda (env proof)
                   (let* ((projected (project-env-json env select-vars))
                          (key (json-string projected)))
                     (when fact-table (proof-collect-facts proof fact-table))
                     (unless (gethash key seen)
                       (setf (gethash key seen) t)
                       (push (list env key proof projected) rows)))))
    (let* ((sorted (sort rows (lambda (a b) (compare-query-rows a b order-specs))))
           (total (length sorted))
           (facts (when fact-table
                    (sort (alexandria:hash-table-values fact-table)
                          (lambda (a b)
                            (or (string< (fact-subject a) (fact-subject b))
                                (and (string= (fact-subject a) (fact-subject b))
                                     (string< (fact-id a) (fact-id b)))))))))
      (if count-only
          (values '() total facts)
          (let* ((start (min offset total))
                 (end (if limit (min total (+ start limit)) total))
                 (sliced (subseq sorted start end))
                 (bindings
                   (mapcar (lambda (row)
                             (let ((obj (fourth row)))
                               (when include-proofs
                                 (setf (gethash "_proof" obj) (proof->json (third row))))
                               obj))
                           sliced)))
            (values bindings total facts))))))

(defmethod query ((kb knowledge-base) (cluster cluster)
                  &key clauses where select order-by limit (offset 0) count-only
                       (include-inferred t) (include-subtypes t) (include-imports nil)
                       (include-proofs nil) (do-backward-rules t) (include-tombstoned nil))
  (when limit
    (unless (and (integerp limit) (>= limit 0))
      (invalid "limit" "~S is not a non-negative integer." limit)))
  (unless (and (integerp offset) (>= offset 0))
    (invalid "offset" "~S is not a non-negative integer." offset))
  (let* ((cluster-id (cluster-id cluster))
         (compiled-clauses
           (append (when clauses (parse-clause-list clauses cluster-id))
                   (when where (parse-clause-list where cluster-id))))
         (goal (if (= 1 (length compiled-clauses))
                   (first compiled-clauses)
                   (list :and compiled-clauses)))
         (all-vars (collect-clause-vars goal))
         (select-vars
           (if select
               (mapcar (lambda (s)
                         (or (logic-var-name s)
                             (invalid "select" "~S is not a ?variable." s)))
                       (as-list select))
               all-vars))
         (order-specs (parse-order-by order-by)))
    (when (null compiled-clauses)
      (invalid "clauses" "query requires clauses or where."))
    (with-read-state (state kb cluster-id)
      (multiple-value-bind (bindings total)
          (run-query-clauses (state-wm state) goal select-vars
                             :order-specs order-specs
                             :limit limit :offset offset :count-only count-only
                             :include-inferred include-inferred
                             :include-subtypes include-subtypes
                             :include-imports include-imports
                             :include-tombstoned include-tombstoned
                             :include-proofs include-proofs
                             :do-backward-rules do-backward-rules)
        (list :bindings bindings
              :total total
              :variables select-vars)))))
