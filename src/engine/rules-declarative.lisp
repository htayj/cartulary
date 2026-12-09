(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*max-forward-rule-iterations* *max-forward-derived-facts*
            *max-backward-table-iterations* materialize-forward-rules)))

;;; Declarative Cluster Rules (Wave B2)
;;; - Persisted `rule` records (:backward and :forward) managed via define-rule / list-rules / undefine-rule.
;;; - :backward rules run lazily during query/ask with variable standardization-apart & SLG-style tabling/cycle detection.
;;; - :forward rules run during build-cluster-state ONLY when the cluster has enabled :forward rules,
;;;   materializing derived facts with real :support :rule justifications (and out_antecedents + min confidence)
;;;   wired directly into the cluster's JTMS graph!

(defparameter *max-forward-rule-iterations* 200)
(defparameter *max-forward-derived-facts* 10000)
(defparameter *max-backward-table-iterations* 200)

;;; AST normalization (Lisp plist/sexpr or JSON hash-table -> canonical JSON hash-table/vector)

(defun normalize-ast-value (value)
  "Convert Lisp plist/symbol AST values into canonical JSON-ready hash-tables/vectors/strings."
  (cond
    ((logic-var-name value) (logic-var-name value))
    ((wildcard-token-p value) "_")
    ((eq value t) t)
    ((null value) nil)
    ((eq value 'null) 'null)
    ((or (stringp value) (realp value)) value)
    ((hash-table-p value)
     (let ((copy (make-hash-table :test 'equal :size (max 4 (hash-table-count value)))))
       (maphash (lambda (k v)
                  (setf (gethash (if (stringp k) k (kebab->snake k)) copy)
                        (normalize-ast-value v)))
                value)
       copy))
    ((and (vectorp value) (not (stringp value)))
     (map 'vector #'normalize-ast-value value))
    ;; Object-ref Lisp shorthands: (:entity x), (:literal v dt?), (:absent)
    ((and (consp value) (eq (first value) :entity) (= 2 (length value)))
     (json-object "entity" (normalize-ast-value (second value))))
    ((and (consp value) (eq (first value) :literal) (<= 2 (length value) 3))
     (let ((obj (json-object "literal" (normalize-ast-value (second value)))))
       (when (third value)
         (setf (gethash "datatype" obj) (vocab-string (third value))))
       obj))
    ((and (consp value) (eq (first value) :absent) (= 1 (length value)))
     (json-object "absent" t))
    ;; Compound Lisp S-expr shorthands: (:and c1 c2 ...), (:or ...), (:not ...), (:optional ...)
    ((and (consp value) (member (first value) '(:and :or :not :optional))
          (not (and (rest value) (keywordp (second value)) (not (member (second value) '(:and :or :not :optional :filter :type :meta-kind :absent :subject :predicate :object))))))
     (let ((op (kebab->snake (first value)))
           (args (if (and (= 1 (length (rest value)))
                          (or (and (vectorp (second value)) (not (stringp (second value))))
                              (and (consp (second value)) (not (keywordp (first (second value)))))))
                     (second value)
                     (rest value))))
       (json-object op (map 'vector #'normalize-ast-value args))))
    ;; Keyword plist -> JSON object
    ((and (consp value) (keywordp (first value)) (evenp (length value)))
     (let ((obj (json-object)))
       (loop for (k v) on value by #'cddr
             do (setf (gethash (kebab->snake k) obj) (normalize-ast-value v)))
       obj))
    ;; Plain list -> JSON array
    ((consp value)
     (map 'vector #'normalize-ast-value value))
    ((keywordp value) (vocab-string value))
    ((symbolp value) (string-downcase (symbol-name value)))
    (t value)))

;;; Rule head parsing & instantiation

(defstruct (compiled-head (:conc-name chead-) (:copier nil))
  (subject nil)
  (predicate nil)
  (object nil)
  (object-kind nil)      ; nil | :entity | :literal | :absent
  (object-datatype nil))

(defun parse-single-head (raw cluster-id)
  (unless (or (hash-table-p raw) (and (consp raw) (keywordp (first raw))))
    (invalid "head" "Rule head pattern must be an object with subject, predicate, object; got ~S." raw))
  (unless (and (ast-present-p raw :subject) (ast-present-p raw :predicate) (ast-present-p raw :object))
    (invalid "head" "Rule head pattern requires subject, predicate, and object."))
  (let* ((subj (parse-subject-term (ast-get raw :subject) t cluster-id))
         (pred (parse-predicate-term (ast-get raw :predicate) t))
         (obj-raw (ast-get raw :object))
         (obj (parse-object-term obj-raw t cluster-id))
         (obj-kind nil)
         (obj-dt nil))
    (when (eq subj :wildcard) (invalid "head.subject" "Rule head subject cannot be a wildcard."))
    (when (eq pred :wildcard) (invalid "head.predicate" "Rule head predicate cannot be a wildcard."))
    (when (eq obj :wildcard) (invalid "head.object" "Rule head object cannot be a wildcard."))
    (cond ((hash-table-p obj-raw)
           (cond ((nth-value 1 (gethash "entity" obj-raw)) (setf obj-kind :entity))
                 ((nth-value 1 (gethash "literal" obj-raw))
                  (setf obj-kind :literal)
                  (alexandria:when-let ((dt (gethash "datatype" obj-raw)))
                    (unless (json-null-p dt)
                      (setf obj-dt (as-vocab 'literal-datatype dt "head.object.datatype")))))
                 ((eq t (gethash "absent" obj-raw)) (setf obj-kind :absent))))
          ((and (consp obj-raw) (eq (first obj-raw) :entity)) (setf obj-kind :entity))
          ((and (consp obj-raw) (eq (first obj-raw) :literal))
           (setf obj-kind :literal obj-dt (third obj-raw)))
          ((and (consp obj-raw) (eq (first obj-raw) :absent)) (setf obj-kind :absent)))
    (make-compiled-head :subject subj :predicate pred :object obj
                        :object-kind obj-kind :object-datatype obj-dt)))

(defun parse-rule-heads (raw cluster-id)
  (let ((items (cond ((hash-table-p raw) (list raw))
                     ((and (vectorp raw) (not (stringp raw))) (coerce raw 'list))
                     ((and (consp raw) (keywordp (first raw))) (list raw))
                     ((consp raw) raw)
                     (t (invalid "head" "Rule head must be a triple pattern or array of patterns.")))))
    (when (null items)
      (invalid "head" "Rule head must contain at least one triple pattern."))
    (mapcar (lambda (h) (parse-single-head h cluster-id)) items)))

(defun instantiate-head (head env wm)
  "Instantiate COMPILED-HEAD under ENV. → (values subject-qid predicate-slug object-ref) or NIL if incomplete."
  (let ((cluster-id (wm-cluster-id wm)))
    (multiple-value-bind (sv sg) (env-resolve (chead-subject head) env)
      (multiple-value-bind (pv pg) (env-resolve (chead-predicate head) env)
        (multiple-value-bind (ov og) (env-resolve (chead-object head) env)
          (when (and sg pg og (stringp sv) (stringp pv) (valid-slug-p pv))
            (let* ((subj-qid (ignore-errors (resolve-ref sv cluster-id)))
                   (obj-ref
                     (cond
                       ((eq (chead-object-kind head) :absent) (make-absent-object))
                       ((and (consp ov) (eq (first ov) :absent-const)) (make-absent-object))
                       ((and (consp ov) (eq (first ov) :entity-const)) (make-entity-object (second ov)))
                       ((and (consp ov) (eq (first ov) :literal-const))
                        (make-literal-object (second ov) (chead-object-datatype head)))
                       ((and (consp ov) (eq (first ov) :flex-string))
                        (let ((raw (second ov)) (qid (third ov))
                              (pdef (wm-predicate-def wm pv)))
                          (cond ((and pdef (eq (predicate-def-value-kind pdef) :literal))
                                 (make-literal-object raw (or (predicate-def-literal-datatype pdef) :string)))
                                ((and qid (or (wm-entity wm qid) (valid-qid-p raw)))
                                 (make-entity-object qid))
                                ((and pdef (eq (predicate-def-value-kind pdef) :entity) qid)
                                 (make-entity-object qid))
                                (t (make-literal-object raw :string)))))
                       ((eq (chead-object-kind head) :entity)
                        (when (stringp ov)
                          (alexandria:when-let ((qid (ignore-errors (resolve-ref ov cluster-id))))
                            (make-entity-object qid))))
                       ((eq (chead-object-kind head) :literal)
                        (ignore-errors (make-literal-object ov (chead-object-datatype head))))
                       (t (ignore-errors (binding-value->object-ref ov wm pv))))))
              (when (and subj-qid obj-ref)
                (values subj-qid pv obj-ref)))))))))

;;; Variable standardization-apart for recursive :backward rules

(defun rename-term (term prefix)
  (if (var-term-p term)
      (list :var (concatenate 'string prefix (subseq (var-term-name term) 1)))
      term))

(defun rename-clause-vars (clause prefix)
  (ecase (first clause)
    ((:and :or :not :optional)
     (list (first clause)
           (mapcar (lambda (sub) (rename-clause-vars sub prefix)) (second clause))))
    (:triple
     (list :triple
           (rename-term (second clause) prefix)
           (rename-term (third clause) prefix)
           (rename-term (fourth clause) prefix)
           (fifth clause)))
    (:filter
     (destructuring-bind (tag vname op val val-present pred) clause
       (list tag
             (concatenate 'string prefix (subseq vname 1))
             op
             (rename-term val prefix)
             val-present
             pred)))
    (:type
     (list :type (concatenate 'string prefix (subseq (second clause) 1)) (third clause) (fourth clause)))
    (:meta-kind
     (list :meta-kind (concatenate 'string prefix (subseq (second clause) 1)) (third clause)))
    (:absent
     (list :absent (rename-term (second clause) prefix) (rename-term (third clause) prefix)))))

(defun rename-head-vars (head prefix)
  (make-compiled-head
   :subject (rename-term (chead-subject head) prefix)
   :predicate (rename-term (chead-predicate head) prefix)
   :object (rename-term (chead-object head) prefix)
   :object-kind (chead-object-kind head)
   :object-datatype (chead-object-datatype head)))

(defun unify-head-term-with-goal (head-term goal-val goal-ground rule-env)
  "Bind head variable or check head constant against a ground goal argument."
  (if (not goal-ground)
      (values rule-env t)
      (cond ((var-term-p head-term)
             (unify-slot head-term goal-val rule-env))
            ((and (consp head-term) (eq (first head-term) :entity-const))
             (if (and (stringp goal-val) (string= (second head-term) goal-val))
                 (values rule-env t)
                 (values nil nil)))
            ((and (consp head-term) (eq (first head-term) :literal-const))
             (if (values-equal-p (second head-term) goal-val)
                 (values rule-env t)
                 (values nil nil)))
            ((and (consp head-term) (eq (first head-term) :absent-const))
             (if (eq goal-val :absent) (values rule-env t) (values nil nil)))
            ((and (consp head-term) (eq (first head-term) :flex-string))
             (if (and (stringp goal-val)
                      (or (string= (second head-term) goal-val)
                          (and (third head-term) (string= (third head-term) goal-val))))
                 (values rule-env t)
                 (values nil nil)))
            (t (if (values-equal-p head-term goal-val)
                   (values rule-env t)
                   (values nil nil))))))

(defun goal-object-canonical (ov og)
  (if (not og)
      (values nil nil)
      (cond ((and (consp ov) (eq (first ov) :entity-const)) (values (second ov) t))
            ((and (consp ov) (eq (first ov) :literal-const)) (values (second ov) t))
            ((and (consp ov) (eq (first ov) :absent-const)) (values :absent t))
            ((and (consp ov) (eq (first ov) :flex-string)) (values (or (third ov) (second ov)) t))
            (t (values ov t)))))

;;; Lazy :backward rule execution with SLG-style tabling & cycle detection

(defun backward-rules-candidates (wm pred-val pred-ground)
  (if pred-ground
      (wm-backward-rules-for wm pred-val)
      (let ((all '()))
        (maphash (lambda (k rules)
                   (declare (ignore k))
                   (dolist (r rules) (pushnew r all :test #'eq)))
                 (wm-backward-rules-by-predicate wm))
        (stable-sort all #'rule-sort-before-p))))

(defun eval-backward-rules (ctx subj pred obj stype env proof cont)
  "Evaluate applicable enabled :backward rules lazily with cycle detection and iterative tabling."
  (let ((wm (qctx-wm ctx)))
    (when (zerop (hash-table-count (wm-backward-rules-by-predicate wm)))
      (return-from eval-backward-rules nil))
    (multiple-value-bind (sv sg) (env-resolve subj env)
      (multiple-value-bind (pv pg) (env-resolve pred env)
        (multiple-value-bind (ov og) (env-resolve obj env)
          (multiple-value-bind (ov-canon og-canon) (goal-object-canonical ov og)
            (let* ((types (when stype (qctx-type-descendants ctx stype (qctx-include-subtypes ctx))))
                   (rules (backward-rules-candidates wm pv pg))
                   (collect-p (qctx-collect-proofs ctx)))
              (flet ((emit-derived (hs hp ho-ref step)
                       (when (fact-subject-matches-types-p ctx hs types)
                         (multiple-value-bind (e1 m1) (unify-slot subj hs env)
                           (when m1
                             (multiple-value-bind (e2 m2) (unify-slot pred hp e1)
                               (when m2
                                 (multiple-value-bind (e3 m3) (unify-object-slot obj ho-ref e2)
                                   (when m3
                                     (funcall cont e3 (if collect-p (cons step proof) proof)
                                              (list hs hp ho-ref)))))))))))
                (dolist (rule rules)
                  (let* ((rname (rule-name rule))
                         (cid (wm-cluster-id wm))
                         (compiled-body (parse-query-clause (rule-body rule) cid))
                         (compiled-heads (parse-rule-heads (rule-head rule) cid)))
                    (dolist (head compiled-heads)
                      (let* ((goal-key (list rname
                                             (if sg sv :var)
                                             (if pg pv :var)
                                             (if og-canon ov-canon :var))))
                        (if (member goal-key (qctx-backward-stack ctx) :test #'equal)
                            ;; Cycle / recursive call detected: mark cyclic & yield tabled answers so far.
                            (progn
                              (setf (gethash goal-key (qctx-backward-cyclic ctx)) t)
                              (dolist (entry (gethash goal-key (qctx-backward-tables ctx)))
                                (destructuring-bind (hs hp ho-ref step) entry
                                  (emit-derived hs hp ho-ref step))))
                            ;; Fresh subgoal activation: evaluate body, table answers, iterate if cyclic.
                            (let* ((prefix (format nil "?_r~D_" (incf (qctx-rename-counter ctx))))
                                   (rhead (rename-head-vars head prefix))
                                   (rbody (rename-clause-vars compiled-body prefix)))
                              (multiple-value-bind (re1 m1) (unify-head-term-with-goal (chead-subject rhead) sv sg '())
                                (when m1
                                  (multiple-value-bind (re2 m2) (unify-head-term-with-goal (chead-predicate rhead) pv pg re1)
                                    (when m2
                                      (multiple-value-bind (re3 m3)
                                          (unify-head-term-with-goal (chead-object rhead) ov-canon og-canon re2)
                                        (when m3
                                          (let ((seen-here (make-hash-table :test 'equal)))
                                            (dolist (entry (gethash goal-key (qctx-backward-tables ctx)))
                                              (let ((k (list (first entry) (second entry) (object-ref-key (third entry)))))
                                                (setf (gethash k seen-here) t)
                                                (emit-derived (first entry) (second entry) (third entry) (fourth entry))))
                                            (push goal-key (qctx-backward-stack ctx))
                                            (unwind-protect
                                                 (loop for iter from 0 below *max-backward-table-iterations*
                                                       for added = nil
                                                       do (eval-clause
                                                           ctx rbody re3 '()
                                                           (lambda (benv bproof)
                                                             (multiple-value-bind (hs hp ho-ref)
                                                                 (instantiate-head rhead benv wm)
                                                               (when (and hs hp ho-ref)
                                                                 (let ((tkey (list hs hp (object-ref-key ho-ref))))
                                                                   (unless (gethash tkey seen-here)
                                                                     (setf (gethash tkey seen-here) t
                                                                           added t)
                                                                     (let ((step (list :backward-rule rname hs hp ho-ref bproof)))
                                                                       (push (list hs hp ho-ref step)
                                                                             (gethash goal-key (qctx-backward-tables ctx)))
                                                                       (emit-derived hs hp ho-ref step))))))))
                                                          (unless (and added (gethash goal-key (qctx-backward-cyclic ctx)))
                                                            (return)))
                                              (pop (qctx-backward-stack ctx))))))))))))))))))))))))

(setf *backward-rule-evaluator* #'eval-backward-rules)

;;; :forward rule materialization (importance-ordered semi-naive fixpoint + :support :rule JTMS)

(defun collect-non-live-out-antecedents (wm clause env)
  "Find non-live (retracted/unjustified) fact IDs matching any :not triple clause under ENV
so defeasible :forward rules record real JTMS out_antecedents."
  (let ((outs '()))
    (labels ((match-neg-triple (subj pred obj)
               (multiple-value-bind (sv sg) (env-resolve subj env)
                 (multiple-value-bind (pv pg) (env-resolve pred env)
                   (multiple-value-bind (ov og) (env-resolve obj env)
                     (declare (ignore ov og))
                     (dolist (fact (wm-non-live-facts wm))
                       (when (and (or (not sg) (string= sv (fact-subject fact)))
                                  (or (not pg) (string= pv (fact-predicate fact)))
                                  (nth-value 1 (unify-object-slot obj (fact-object fact) env)))
                         (pushnew (fact-id fact) outs :test #'string=)))))))
             (walk (c)
               (case (first c)
                 (:and (dolist (sub (second c)) (walk sub)))
                 (:not
                  (dolist (sub (second c))
                    (when (eq (first sub) :triple)
                      (match-neg-triple (second sub) (third sub) (fourth sub))))))))
      (walk clause)
      (sort outs #'string<))))

(defun collect-forward-antecedents (proof)
  "Return (values sorted-fact-ids min-confidence) from PROOF steps."
  (let ((fids (make-hash-table :test 'equal))
        (min-conf 1))
    (labels ((walk (steps)
               (dolist (step steps)
                 (case (first step)
                   (:fact
                    (let ((f (second step)))
                      (setf (gethash (fact-id f) fids) t
                            min-conf (min min-conf (fact-confidence f)))))
                   (:inverse
                    (let ((src (third step)))
                      (setf (gethash (fact-id src) fids) t
                            min-conf (min min-conf (fact-confidence src)))))
                   (:backward-rule (walk (sixth step)))))))
      (walk proof))
    (values (sort (alexandria:hash-table-keys fids) #'string<) min-conf)))

(defun materialize-forward-rules (wm jtms)
  "Execute enabled :forward rules on WM in importance order via semi-naive fixpoint.
Materializes derived facts into WM and wires :support :rule justifications (with
antecedents, out_antecedents, and min confidence) into JTMS.
Zero overhead when WM has no enabled :forward rules. Returns count of derived facts."
  (let ((rules (wm-forward-rules wm)))
    (when (null rules)
      (return-from materialize-forward-rules 0))
    (let* ((cluster-id (wm-cluster-id wm))
           (now (now-timestamp))
           (compiled (mapcar (lambda (r)
                               (list r
                                     (parse-query-clause (rule-body r) cluster-id)
                                     (parse-rule-heads (rule-head r) cluster-id)))
                             rules))
           (triple-to-fact (make-hash-table :test 'equal))
           (seen-justs (make-hash-table :test 'equal))
           (derived-count 0)
           (added-any-just nil))
      ;; Seed existing live facts so derived triples attach alternate justifications instead of duplicating.
      (dolist (fact (wm-live-facts wm))
        (let ((tkey (list (fact-subject fact) (fact-predicate fact) (fact-object-key fact))))
          (unless (gethash tkey triple-to-fact)
            (setf (gethash tkey triple-to-fact) fact))))
      (loop for iter from 0 below *max-forward-rule-iterations*
            for changed = nil
            do (dolist (entry compiled)
                 (destructuring-bind (rule body heads) entry
                   (let* ((rname (rule-name rule))
                          (imp (rule-importance rule))
                          (ctx (make-query-context wm
                                                   :include-inferred t
                                                   :include-subtypes t
                                                   :include-imports nil
                                                   :do-backward-rules nil
                                                   :collect-proofs t))
                          (firings '()))
                     ;; Collect firings for this rule before mutating WM indexes.
                     (eval-clause ctx body '() '()
                                  (lambda (env proof)
                                    (push (cons env proof) firings)))
                     (dolist (firing (nreverse firings))
                       (let ((env (car firing))
                             (proof (cdr firing)))
                         (multiple-value-bind (ants min-conf) (collect-forward-antecedents proof)
                           (let ((outs (collect-non-live-out-antecedents wm body env)))
                             (dolist (head heads)
                               (multiple-value-bind (hs hp ho-ref) (instantiate-head head env wm)
                                 (when (and hs hp ho-ref)
                                   (let* ((obj-key (object-ref-key ho-ref))
                                          (tkey (list hs hp obj-key))
                                          (target-fact (gethash tkey triple-to-fact)))
                                     (unless target-fact
                                       (when (< derived-count *max-forward-derived-facts*)
                                         (let* ((fid (make-uuid-v5
                                                      (format nil "forward:~A:~A:~A:~A" cluster-id hs hp obj-key)))
                                                (fact (make-instance 'fact
                                                                     :id fid
                                                                     :cluster-id cluster-id
                                                                     :subject hs
                                                                     :predicate hp
                                                                     :object ho-ref
                                                                     :status :active
                                                                     :asserted-by (format nil "rule:~A" rname)
                                                                     :source-ref (format nil "rule:~A" rname)
                                                                     :confidence min-conf
                                                                     :created-at now)))
                                           (wm-index-live-fact wm fact :derived t)
                                           (cartulary.jtms:add-fact-node jtms fact)
                                           (setf (gethash tkey triple-to-fact) fact
                                                 target-fact fact
                                                 changed t)
                                           (incf derived-count))))
                                     (when target-fact
                                       (let* ((fid (fact-id target-fact))
                                              (jkey (list fid rname ants outs)))
                                         (unless (or (gethash jkey seen-justs)
                                                     ;; Avoid self-referential justification loops
                                                     (member fid ants :test #'string=))
                                           (setf (gethash jkey seen-justs) t)
                                           (let* ((jid (make-uuid-v5
                                                        (format nil "forward-just:~A:~A:~{~A~^,~}:~{~A~^,~}"
                                                                fid rname ants outs)))
                                                  (detail (json-object "rule" rname
                                                                       "importance" imp
                                                                       "confidence" min-conf))
                                                  (just (make-instance 'justification
                                                                       :id jid
                                                                       :fact-id fid
                                                                       :support :rule
                                                                       :rule-name rname
                                                                       :antecedents ants
                                                                       :out-antecedents outs
                                                                       :detail detail
                                                                       :created-at now)))
                                             (wm-index-justification wm just)
                                             (cartulary.jtms:add-justification-record jtms just)
                                             (setf added-any-just t
                                                   changed t))))))))))))))))
               (unless changed (return)))
      (when added-any-just
        (cartulary.jtms:relabel jtms))
      derived-count)))

(setf *forward-rule-materializer* #'materialize-forward-rules)

;;; Protocol methods: define-rule, list-rules, undefine-rule

(defmethod define-rule ((kb knowledge-base) (cluster string) name
                        &rest arguments &key direction importance body head enabled description
                                             agent-id expected-version)
  (declare (ignore direction importance body head enabled description agent-id expected-version))
  (apply #'define-rule kb (find-cluster kb cluster) name arguments))

(defmethod define-rule ((kb knowledge-base) (cluster cluster) name
                        &key (direction :backward) (importance 0) body head (enabled t)
                             description agent-id expected-version)
  (let* ((cluster-id (cluster-id cluster))
         (slug (check-slug name :field "name"))
         (dir (as-vocab 'rule-direction direction "direction"))
         (imp (if (realp importance) importance (invalid "importance" "~S is not a number." importance)))
         (norm-body (normalize-ast-value body))
         (norm-head (normalize-ast-value head)))
    (when (null body) (invalid "body" "Rule requires a non-empty body."))
    (when (null head) (invalid "head" "Rule requires a head triple pattern."))
    ;; Validate both body and head ASTs before committing.
    (parse-query-clause norm-body cluster-id)
    (parse-rule-heads norm-head cluster-id)
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (null expected-version))
      (check-revision-mutable kb (state-cluster state))
      (check-expected-version state expected-version)
      (let* ((now (now-timestamp))
             (rule (make-instance 'rule
                                  :cluster-id cluster-id
                                  :name slug
                                  :direction dir
                                  :importance imp
                                  :body norm-body
                                  :head norm-head
                                  :enabled-p (and enabled t)
                                  :description (unless (json-null-p description) description)
                                  :created-by agent-id
                                  :created-at now))
             (changeset (make-changeset :cluster-id cluster-id
                                        :expected-version (state-version state)
                                        :agent-id agent-id)))
        (changeset-upsert changeset rule)
        (let ((new-state (commit-to-state kb state changeset)))
          (list :rule (wm-rule (state-wm new-state) slug)
                :cluster-version (state-version new-state)
                :derived-fact-count (hash-table-count (wm-derived-fact-ids (state-wm new-state)))))))))

(defmethod list-rules ((kb knowledge-base) (cluster string) &rest arguments &key direction enabled-only)
  (declare (ignore direction enabled-only))
  (apply #'list-rules kb (find-cluster kb cluster) arguments))

(defmethod list-rules ((kb knowledge-base) (cluster cluster) &key direction enabled-only)
  (let ((dir (and direction (as-vocab 'rule-direction direction "direction"))))
    (with-cluster-lock (kb (cluster-id cluster))
      (let* ((state (ensure-cluster-state kb (cluster-id cluster)))
             (rules (remove-if-not
                     (lambda (r)
                       (and (or (null dir) (eq dir (rule-direction r)))
                            (or (not enabled-only) (rule-enabled-p r))))
                     (copy-list (snapshot-rules (state-snapshot state)))))
             (sorted (stable-sort rules #'rule-sort-before-p)))
        (list :rules sorted :total (length sorted))))))

(defmethod undefine-rule ((kb knowledge-base) (cluster string) name
                          &rest arguments &key agent-id expected-version)
  (declare (ignore agent-id expected-version))
  (apply #'undefine-rule kb (find-cluster kb cluster) name arguments))

(defmethod undefine-rule ((kb knowledge-base) (cluster cluster) name &key agent-id expected-version)
  (let ((cluster-id (cluster-id cluster))
        (slug (check-slug name :field "name")))
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (null expected-version))
      (check-revision-mutable kb (state-cluster state))
      (check-expected-version state expected-version)
      (unless (wm-rule (state-wm state) slug)
        (error 'not-found :kind "rule" :id slug
                          :message (format nil "Rule ~A does not exist in ~A." slug cluster-id)))
      (let ((changeset (make-changeset :cluster-id cluster-id
                                       :expected-version (state-version state)
                                       :agent-id agent-id)))
        (changeset-update changeset :rule-delete :cluster-id cluster-id :name slug)
        (let ((new-state (commit-to-state kb state changeset)))
          (list :deleted slug
                :cluster-version (state-version new-state)))))))
