(in-package #:cartulary.joshua)

;;; Ground & N-ary Statement <-> Cartulary Triple codec and canonical predication identity table.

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
