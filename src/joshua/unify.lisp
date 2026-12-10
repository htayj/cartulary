(in-package #:cartulary.joshua)

;;; Robinson unification (with occurs check) and Joshua goal -> Cartulary query AST compiler.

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
