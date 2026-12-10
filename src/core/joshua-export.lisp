(in-package #:cartulary.core)

;;; Native Symbolics Joshua 237.3 exporter (:per-predicate and :typed-generic modes).
;;; Supports tms=:ltms (ltms:ltms-predicate-model) and tms=:default (default-predicate-model).
;;; Defaults: status=:active, encoding=:ascii-lossy (Genera 8.3/8.5 LMCS 7-bit ASCII safe).

(defun joshua-sanitize-symbol (text &optional (fallback "unnamed"))
  "Convert TEXT into a lowercase ASCII Lisp symbol token safe for CL:READ and Joshua."
  (let* ((s (with-output-to-string (out)
              (loop for c across (or text "")
                    for lo = (char-downcase c)
                    do (cond ((or (char<= #\a lo #\z) (char<= #\0 lo #\9)
                                  (find lo "-_+*!?"))
                              (write-char lo out))
                             ((or (char= lo #\/) (char= lo #\@) (char= lo #\.))
                              (write-char #\- out))
                             (t (write-char #\- out))))))
         (trimmed (string-trim "-" s)))
    (cond ((zerop (length trimmed)) fallback)
          ;; Avoid tokens that read as numbers (e.g. "123" or "+1" or "-2")
          ((ignore-errors (numberp (let ((*read-eval* nil))
                                     (read-from-string trimmed))))
           (concatenate 'string "e-" trimmed))
          (t trimmed))))

(defun joshua-entity-symbol (qid cluster-id)
  "Map QID to a bare slug symbol for same-cluster entities or cluster--slug for external refs."
  (if (valid-qid-p qid)
      (multiple-value-bind (ecid slug) (parse-qid qid)
        (if (string= ecid cluster-id)
            (joshua-sanitize-symbol slug "entity")
            (format nil "~A--~A"
                    (joshua-sanitize-symbol ecid "ext")
                    (joshua-sanitize-symbol slug "entity"))))
      (joshua-sanitize-symbol qid "entity")))

(defun joshua-lisp-string (text encoding)
  (let ((s (encode-export-string (or text "") encoding :strip-controls t)))
    (with-output-to-string (out)
      (write-char #\" out)
      (loop for c across s
            do (when (or (char= c #\\) (char= c #\"))
                 (write-char #\\ out))
               (write-char c out))
      (write-char #\" out))))

(defun joshua-tms-model-name (tms)
  (ecase tms
    (:ltms "ltms:ltms-predicate-model")
    (:default "default-predicate-model")))

(defun joshua-infer-predicate-signature (pred-slug pdef facts entities-by-qid)
  "Derive (values domain-arg range-arg) symbol strings for (define-predicate <pred> (<dom> <rng>) ...)."
  (let ((dom nil)
        (rng nil))
    (when pdef
      (when (predicate-def-domain-types pdef)
        (setf dom (joshua-sanitize-symbol (first (predicate-def-domain-types pdef)) "subject")))
      (cond
        ((and (eq (predicate-def-value-kind pdef) :entity) (predicate-def-range-types pdef))
         (setf rng (joshua-sanitize-symbol (first (predicate-def-range-types pdef)) "object")))
        ((and (eq (predicate-def-value-kind pdef) :literal) (predicate-def-literal-datatype pdef))
         (setf rng (joshua-sanitize-symbol (vocab-string (predicate-def-literal-datatype pdef)) "value")))))
    ;; Fall back to observed facts for undeclared or untyped predicates
    (unless (and dom rng)
      (let ((subj-types (make-hash-table :test 'equal))
            (obj-types (make-hash-table :test 'equal))
            (lit-kinds (make-hash-table :test 'equal)))
        (dolist (f facts)
          (when (string= (fact-predicate f) pred-slug)
            (let* ((se (gethash (fact-subject f) entities-by-qid))
                   (st (and se (entity-type-slug se))))
              (when st (setf (gethash st subj-types) t)))
            (let ((obj (fact-object f)))
              (cond ((entity-object-p obj)
                     (let* ((oe (gethash (object-qid obj) entities-by-qid))
                            (ot (and oe (entity-type-slug oe))))
                       (when ot (setf (gethash ot obj-types) t))))
                    ((literal-object-p obj)
                     (let ((dt (object-literal-datatype obj))
                           (val (object-literal-value obj)))
                       (setf (gethash (cond (dt (vocab-string dt))
                                            ((integerp val) "integer")
                                            ((realp val) "decimal")
                                            ((or (eq val t) (null val)) "boolean")
                                            (t "string"))
                                      lit-kinds)
                             t)))))))
        (unless dom
          (let ((keys (alexandria:hash-table-keys subj-types)))
            (setf dom (if (= 1 (length keys))
                          (joshua-sanitize-symbol (first keys) "subject")
                          "subject"))))
        (unless rng
          (let ((okeys (alexandria:hash-table-keys obj-types))
                (lkeys (alexandria:hash-table-keys lit-kinds)))
            (setf rng (cond ((and (= 1 (length okeys)) (null lkeys))
                             (joshua-sanitize-symbol (first okeys) "object"))
                            ((and (= 1 (length lkeys)) (null okeys))
                             (joshua-sanitize-symbol (first lkeys) "value"))
                            (okeys "object")
                            (t "value")))))))
    (when (string-equal dom rng)
      (setf rng (concatenate 'string "target-" rng)))
    (values dom rng)))

(defun joshua-format-literal-object (obj encoding)
  (let ((val (object-literal-value obj))
        (dt (object-literal-datatype obj)))
    (cond
      ((or (eq dt :integer) (and (null dt) (integerp val)))
       (format nil "~D" val))
      ((or (eq dt :decimal) (and (null dt) (realp val) (not (integerp val))))
       (statice-single-float-literal val))
      ((or (eq dt :boolean) (and (null dt) (or (eq val t) (null val))))
       (if val "T" "NIL"))
      ((stringp val)
       (joshua-lisp-string val encoding))
      (t
       (joshua-lisp-string (json-string val) encoding)))))

(defun joshua-var-token-p (value)
  (and (stringp value) (>= (length value) 2) (char= (char value 0) #\?)))

(defun joshua-rule-term (value cid encoding)
  (cond
    ((or (null value) (equal value "_")) "?_")
    ((joshua-var-token-p value)
     (concatenate 'string "?" (joshua-sanitize-symbol (subseq value 1) "v")))
    ((hash-table-p value)
     (cond ((nth-value 1 (gethash "entity" value))
            (joshua-entity-symbol (gethash "entity" value) cid))
           ((nth-value 1 (gethash "literal" value))
            (let ((val (gethash "literal" value))
                  (dt (alexandria:when-let ((d (gethash "datatype" value)))
                        (ignore-errors (parse-vocab 'literal-datatype d)))))
              (joshua-format-literal-object (list :literal val dt) encoding)))
           ((eq t (gethash "absent" value)) "ABSENT")
           (t (joshua-lisp-string (json-string value) encoding))))
    ((stringp value)
     (if (or (valid-qid-p value) (valid-slug-p value))
         (joshua-entity-symbol value cid)
         (joshua-lisp-string value encoding)))
    ((integerp value) (format nil "~D" value))
    ((realp value) (statice-single-float-literal value))
    ((eq value t) "T")
    (t (joshua-lisp-string (json-string value) encoding))))

(defun joshua-filter-operator (op)
  "Map Cartulary filter OP string to a safe Joshua/Lisp operator token."
  (cond ((string= op "=") "=")
        ((string= op "<") "<")
        ((string= op "<=") "<=")
        ((string= op ">") ">")
        ((string= op ">=") ">=")
        ((string= op "!=") "/=")
        (t (joshua-sanitize-symbol op "filter"))))

(defun joshua-collect-rule-predicates (node table)
  "Register predicate slugs mentioned in rule AST NODE into TABLE."
  (cond
    ((or (vectorp node) (listp node))
     (unless (stringp node)
       (map nil (lambda (item) (joshua-collect-rule-predicates item table)) node)))
    ((hash-table-p node)
     (let ((pred (gethash "predicate" node)))
       (when (and (stringp pred) (not (joshua-var-token-p pred)) (not (string= pred "_"))
                  (valid-slug-p pred))
         (setf (gethash pred table) t)))
     (dolist (k '("and" "or" "not" "optional"))
       (alexandria:when-let ((sub (gethash k node)))
         (joshua-collect-rule-predicates sub table))))))

(defun joshua-rule-uses-clause-p (node key)
  "True when rule AST NODE contains a hash-table clause with KEY."
  (cond
    ((or (vectorp node) (listp node))
     (and (not (stringp node))
          (some (lambda (item) (joshua-rule-uses-clause-p item key)) node)))
    ((hash-table-p node)
     (or (nth-value 1 (gethash key node))
         (some (lambda (k)
                 (alexandria:when-let ((sub (gethash k node)))
                   (joshua-rule-uses-clause-p sub key)))
               '("and" "or" "not" "optional"))))
    (t nil)))

(defun joshua-format-rule-clause (clause cid encoding)
  "Render a declarative Cartulary rule clause AST as a Joshua bracketed predication form."
  (cond
    ((or (and (vectorp clause) (not (stringp clause))) (consp clause))
     (let ((items (map 'list (lambda (c) (joshua-format-rule-clause c cid encoding)) clause)))
       (if (= 1 (length items))
           (first items)
           (format nil "[and ~{~A~^ ~}]" items))))
    ((hash-table-p clause)
     (cond
       ((nth-value 1 (gethash "and" clause))
        (let ((items (map 'list (lambda (c) (joshua-format-rule-clause c cid encoding))
                          (gethash "and" clause))))
          (if (= 1 (length items)) (first items) (format nil "[and ~{~A~^ ~}]" items))))
       ((nth-value 1 (gethash "or" clause))
        (format nil "[or ~{~A~^ ~}]"
                (map 'list (lambda (c) (joshua-format-rule-clause c cid encoding))
                     (gethash "or" clause))))
       ((nth-value 1 (gethash "not" clause))
        (format nil "[not ~A]" (joshua-format-rule-clause (gethash "not" clause) cid encoding)))
       ((nth-value 1 (gethash "optional" clause))
        (format nil "[optional ~A]" (joshua-format-rule-clause (gethash "optional" clause) cid encoding)))
       ((nth-value 1 (gethash "type" clause))
        (let ((spec (gethash "type" clause)))
          (format nil "[nh-entity ~A ~A ?_]"
                  (joshua-rule-term (and (hash-table-p spec) (gethash "var" spec)) cid encoding)
                  (joshua-sanitize-symbol (and (hash-table-p spec) (gethash "type" spec)) "general"))))
       ((nth-value 1 (gethash "meta_kind" clause))
        (let ((spec (gethash "meta_kind" clause)))
          (format nil "[nh-meta-kind ~A ~A]"
                  (joshua-rule-term (and (hash-table-p spec) (gethash "var" spec)) cid encoding)
                  (joshua-sanitize-symbol (and (hash-table-p spec) (gethash "meta_kind" spec)) "general"))))
       ((nth-value 1 (gethash "absent" clause))
        (let ((spec (gethash "absent" clause)))
          (format nil "[absent-fact ~A ~A]"
                  (joshua-rule-term (and (hash-table-p spec) (gethash "subject" spec)) cid encoding)
                  (joshua-sanitize-symbol (and (hash-table-p spec) (gethash "predicate" spec)) "pred"))))
       ((nth-value 1 (gethash "filter" clause))
        (let* ((spec (gethash "filter" clause))
               (var (joshua-rule-term (and (hash-table-p spec) (gethash "var" spec)) cid encoding))
               (op (or (and (hash-table-p spec) (gethash "op" spec)) "="))
               (val (and (hash-table-p spec) (gethash "value" spec))))
          (format nil "(~A ~A ~A)" (joshua-filter-operator op) var
                  (joshua-rule-term val cid encoding))))
       (t
        (let ((subj (joshua-rule-term (gethash "subject" clause) cid encoding))
              (pred-raw (gethash "predicate" clause))
              (obj (joshua-rule-term (gethash "object" clause) cid encoding)))
          (format nil "[~A ~A ~A]"
                  (if (joshua-var-token-p pred-raw)
                      (joshua-rule-term pred-raw cid encoding)
                      (joshua-sanitize-symbol pred-raw "pred"))
                  subj obj)))))
    (t (joshua-rule-term clause cid encoding))))

(defun write-joshua-rules (rules cid encoding stream)
  (let ((sorted (stable-sort (copy-list (remove-if-not #'rule-enabled-p rules))
                             (lambda (a b)
                               (or (> (rule-importance a) (rule-importance b))
                                   (and (= (rule-importance a) (rule-importance b))
                                        (string< (rule-name a) (rule-name b))))))))
    (dolist (rule sorted)
      (when (rule-description rule)
        (format stream ";;; ~A~%" (encode-export-string (rule-description rule) encoding :strip-controls t)))
      (let* ((rname (joshua-sanitize-symbol (rule-name rule) "rule"))
             (dir (vocab-string (rule-direction rule)))
             (imp (rule-importance rule))
             (body-form (joshua-format-rule-clause (rule-body rule) cid encoding))
             (head (rule-head rule))
             (head-form (if (and (or (vectorp head) (consp head)) (not (stringp head)))
                            (let ((forms (map 'list (lambda (h) (joshua-format-rule-clause h cid encoding)) head)))
                              (if (= 1 (length forms))
                                  (first forms)
                                  (format nil "[and ~{~A~^ ~}]" forms)))
                            (joshua-format-rule-clause head cid encoding))))
        (if (zerop imp)
            (format stream "(defrule ~A (:~A)~%  IF ~A~%  THEN ~A)~%~%" rname dir body-form head-form)
            (format stream "(defrule ~A (:~A :importance ~A)~%  IF ~A~%  THEN ~A)~%~%"
                    rname dir imp body-form head-form))))))

(defun write-joshua-per-predicate (prepared meta stream tms)
  (let* ((encoding (getf meta :encoding))
         (retracted-ids (getf meta :retracted-ids))
         (cluster (snapshot-cluster prepared))
         (cid (cluster-id cluster))
         (pkg-sym (format nil "cartulary-~A-joshua" (joshua-sanitize-symbol cid "graph")))
         (pkg-upper (string-upcase pkg-sym))
         (model (joshua-tms-model-name tms))
         (entities (stable-sort (copy-list (snapshot-entities prepared))
                                #'string< :key #'entity-slug))
         (entities-by-qid (make-hash-table :test 'equal))
         (pdefs-by-slug (make-hash-table :test 'equal))
         (facts (stable-sort (copy-list (snapshot-facts prepared))
                             (lambda (a b)
                               (let ((sa (joshua-entity-symbol (fact-subject a) cid))
                                     (sb (joshua-entity-symbol (fact-subject b) cid)))
                                 (or (string< sa sb)
                                     (and (string= sa sb)
                                          (or (string< (fact-predicate a) (fact-predicate b))
                                              (and (string= (fact-predicate a) (fact-predicate b))
                                                   (string< (fact-id a) (fact-id b))))))))))
         (rules (snapshot-rules prepared))
         (non-absent-preds (make-hash-table :test 'equal))
         (has-absent nil)
         (has-meta-kind nil))
    (dolist (e entities) (setf (gethash (entity-qid e) entities-by-qid) e))
    (dolist (pd (snapshot-predicate-defs prepared))
      (setf (gethash (predicate-def-slug pd) pdefs-by-slug) pd))
    (dolist (f facts)
      (if (absent-object-p (fact-object f))
          (setf has-absent t)
          (setf (gethash (fact-predicate f) non-absent-preds) t)))
    ;; Also include declared predicate-defs and rule predicates so schemas are complete
    (dolist (pd (snapshot-predicate-defs prepared))
      (setf (gethash (predicate-def-slug pd) non-absent-preds) t))
    (dolist (r rules)
      (when (rule-enabled-p r)
        (joshua-collect-rule-predicates (rule-body r) non-absent-preds)
        (joshua-collect-rule-predicates (rule-head r) non-absent-preds)
        (when (or (joshua-rule-uses-clause-p (rule-body r) "absent")
                  (joshua-rule-uses-clause-p (rule-head r) "absent"))
          (setf has-absent t))
        (when (or (joshua-rule-uses-clause-p (rule-body r) "meta_kind")
                  (joshua-rule-uses-clause-p (rule-head r) "meta_kind"))
          (setf has-meta-kind t))))
    (let ((pred-slugs (sort (alexandria:hash-table-keys non-absent-preds) #'string<)))
      (format stream ";;; -*- Mode: Joshua; Syntax: Joshua; Package: (~A :use (joshua scl)); Base: 10; Lowercase: Yes -*-~%"
              pkg-sym)
      (format stream ";;; Cartulary Joshua 237.3 export: cluster ~A version ~D (mode: per-predicate, tms: ~(~A~))~%~%"
              (encode-export-string cid encoding :strip-controls t)
              (cluster-version cluster) tms)
      (format stream "(defpackage ~A~%  (:use \"JOSHUA\" \"SCL\"))~%~%" pkg-sym)
      (format stream "(in-package ~A)~%~%" (joshua-lisp-string pkg-upper encoding))
      (format stream "(defparameter *cartulary-export-manifest*~%  '(:cluster ~A :version ~D :mode :per-predicate :tms :~(~A~) :entities ~D :facts ~D :retracted-ids (~{~A~^ ~})))~%~%"
              (joshua-lisp-string cid encoding)
              (cluster-version cluster)
              tms
              (length entities)
              (length facts)
              (mapcar (lambda (rid) (joshua-lisp-string rid encoding)) retracted-ids))
      ;; Base predicates
      (format stream "(define-predicate nh-entity (entity kind label)~%  (no-variables-in-data-mixin ~A))~%~%"
              model)
      (when has-meta-kind
        (format stream "(define-predicate nh-meta-kind (entity meta-kind)~%  (no-variables-in-data-mixin ~A))~%~%"
                model))
      (when has-absent
        (format stream "(define-predicate absent-fact (subject predicate)~%  (no-variables-in-data-mixin ~A))~%~%"
                model))
      ;; Domain predicates
      (dolist (slug pred-slugs)
        (multiple-value-bind (dom rng)
            (joshua-infer-predicate-signature slug (gethash slug pdefs-by-slug) facts entities-by-qid)
          (format stream "(define-predicate ~A (~A ~A)~%  (no-variables-in-data-mixin ~A))~%~%"
                  (joshua-sanitize-symbol slug "pred") dom rng model)))
      ;; Declarative cluster rules
      (when rules
        (write-joshua-rules rules cid encoding stream))
      ;; Assertion function
      (format stream "(defun assert-cartulary-graph (&key (clear-database t))~%")
      (format stream "  (when clear-database~%    (clear t nil))~%")
      (dolist (e entities)
        (let ((esym (joshua-entity-symbol (entity-qid e) cid))
              (tsym (joshua-sanitize-symbol (or (entity-type-slug e) (vocab-string (entity-meta-kind e))) "general"))
              (label (or (entity-canonical-name e) (entity-slug e))))
          (format stream "  (tell [nh-entity ~A ~A ~A] :justification :premise)~%"
                  esym tsym (joshua-lisp-string label encoding))
          (when has-meta-kind
            (format stream "  (tell [nh-meta-kind ~A ~A] :justification :premise)~%"
                    esym (joshua-sanitize-symbol (vocab-string (entity-meta-kind e)) "general")))))
      (dolist (f facts)
        (let ((subj (joshua-entity-symbol (fact-subject f) cid))
              (pred (joshua-sanitize-symbol (fact-predicate f) "pred"))
              (obj (fact-object f)))
          (cond
            ((absent-object-p obj)
             (format stream "  (tell [absent-fact ~A ~A] :justification :premise)~%" subj pred))
            ((entity-object-p obj)
             (format stream "  (tell [~A ~A ~A] :justification :premise)~%"
                     pred subj (joshua-entity-symbol (object-qid obj) cid)))
            (t
             (format stream "  (tell [~A ~A ~A] :justification :premise)~%"
                     pred subj (joshua-format-literal-object obj encoding))))))
      (format stream "  (list :entities ~D :facts ~D))~%" (length entities) (length facts)))))

(defun write-joshua-typed-generic (prepared meta stream tms)
  "Emit streaming full-corpus S-expression format with left-to-right discrimination-net argument order:
  (:manifest :cluster ... :version ... :retracted-ids (...))
  (:e slug type label)
  (:r subj pred target fact-id)
  (:s subj pred val fact-id)
  (:i subj pred val fact-id)
  (:f subj pred val fact-id)
  (:b subj pred val fact-id)
  (:a subj pred fact-id)"
  (let* ((encoding (getf meta :encoding))
         (retracted-ids (getf meta :retracted-ids))
         (cluster (snapshot-cluster prepared))
         (cid (cluster-id cluster))
         (entities (stable-sort (copy-list (snapshot-entities prepared))
                                #'string< :key #'entity-slug))
         (facts (stable-sort (copy-list (snapshot-facts prepared))
                             (lambda (a b)
                               (let ((sa (joshua-entity-symbol (fact-subject a) cid))
                                     (sb (joshua-entity-symbol (fact-subject b) cid)))
                                 (or (string< sa sb)
                                     (and (string= sa sb)
                                          (or (string< (fact-predicate a) (fact-predicate b))
                                              (and (string= (fact-predicate a) (fact-predicate b))
                                                   (string< (fact-id a) (fact-id b))))))))))
         (rows '())
         (n-ref 0) (n-str 0) (n-int 0) (n-dec 0) (n-bool 0) (n-abs 0))
    (dolist (e entities)
      (let ((esym (joshua-entity-symbol (entity-qid e) cid))
            (tsym (joshua-sanitize-symbol (or (entity-type-slug e) (vocab-string (entity-meta-kind e))) "general"))
            (label (or (entity-canonical-name e) (entity-slug e))))
        (push (format nil "(:e ~A ~A ~A)" esym tsym (joshua-lisp-string label encoding)) rows)))
    (dolist (f facts)
      (let ((subj (joshua-entity-symbol (fact-subject f) cid))
            (pred (joshua-sanitize-symbol (fact-predicate f) "pred"))
            (fid (joshua-lisp-string (fact-id f) encoding))
            (obj (fact-object f)))
        (cond
          ((entity-object-p obj)
           (incf n-ref)
           (push (format nil "(:r ~A ~A ~A ~A)" subj pred (joshua-entity-symbol (object-qid obj) cid) fid) rows))
          ((absent-object-p obj)
           (incf n-abs)
           (push (format nil "(:a ~A ~A ~A)" subj pred fid) rows))
          (t
           (let ((val (object-literal-value obj))
                 (dt (object-literal-datatype obj)))
             (cond
               ((or (eq dt :integer) (and (null dt) (integerp val)))
                (incf n-int)
                (push (format nil "(:i ~A ~A ~D ~A)" subj pred val fid) rows))
               ((or (eq dt :decimal) (and (null dt) (realp val) (not (integerp val))))
                (incf n-dec)
                (push (format nil "(:f ~A ~A ~A ~A)" subj pred (statice-single-float-literal val) fid) rows))
               ((or (eq dt :boolean) (and (null dt) (or (eq val t) (null val))))
                (incf n-bool)
                (push (format nil "(:b ~A ~A ~A ~A)" subj pred (if val "T" "NIL") fid) rows))
               (t
                (incf n-str)
                (let ((sval (if (stringp val) val (json-string val))))
                  (push (format nil "(:s ~A ~A ~A ~A)" subj pred (joshua-lisp-string sval encoding) fid) rows)))))))))
    ;; Manifest header first
    (format stream "(:manifest :cluster ~A :version ~D :entities ~D :active-facts ~D :retracted-filtered ~D :ref ~D :string ~D :integer ~D :decimal ~D :boolean ~D :absent ~D :tms :~(~A~) :retracted-ids (~{~A~^ ~}))~%"
            (joshua-lisp-string cid encoding)
            (cluster-version cluster)
            (length entities)
            (length facts)
            (length retracted-ids)
            n-ref n-str n-int n-dec n-bool n-abs
            tms
            (mapcar (lambda (rid) (joshua-lisp-string rid encoding)) retracted-ids))
    (dolist (row (nreverse rows))
      (write-line row stream))))

;;; Public entry point & write-snapshot method

(defun snapshot->joshua (snapshot stream
                         &key (include-justifications t include-justifications-p)
                              status encoding subgraph (hops 0) (closed t)
                              since-revision dedup-anchors justifications
                              mode tms)
  "Serialize SNAPSHOT to STREAM as Symbolics Joshua 237.3 source (:per-predicate) or streaming data (:typed-generic)."
  (let* ((eff-mode (check-vocab 'joshua-mode (or mode :per-predicate) :field "mode"))
         (eff-tms (check-vocab 'joshua-tms
                               (or tms (if (eq eff-mode :typed-generic) :default :ltms))
                               :field "tms")))
    (multiple-value-bind (prepared meta)
        (apply #'prepare-export-snapshot snapshot
               :status status :encoding encoding
               :subgraph subgraph :hops hops :closed closed
               :since-revision since-revision
               :dedup-anchors dedup-anchors :justifications justifications
               :default-status :active
               :default-encoding :ascii-lossy
               :default-dedup-anchors :omit
               :apply-lossy-transform nil
               (when include-justifications-p
                 (list :include-justifications include-justifications)))
      (ecase eff-mode
        (:per-predicate (write-joshua-per-predicate prepared meta stream eff-tms))
        (:typed-generic (write-joshua-typed-generic prepared meta stream eff-tms)))))
  snapshot)

(defmethod write-snapshot ((format (eql :joshua)) snapshot stream
                           &key (include-justifications t include-justifications-p)
                                status encoding subgraph (hops 0) (closed t)
                                since-revision dedup-anchors justifications
                                profile mode tms)
  (declare (ignore profile))
  (apply #'snapshot->joshua snapshot stream
         :status status :encoding encoding
         :subgraph subgraph :hops hops :closed closed
         :since-revision since-revision
         :dedup-anchors dedup-anchors :justifications justifications
         :mode mode :tms tms
         (when include-justifications-p
           (list :include-justifications include-justifications))))

;;; Round-Trip Joshua Derivation S-Expression Parser

(defun joshua-sexp->string (val field)
  (cond ((stringp val) val)
        ((and (consp val) (member (first val) '(:sym :kw))) (string-downcase (second val)))
        ((keywordp val) (string-downcase (symbol-name val)))
        (t (invalid field "Expected a string or symbol for ~A, got ~S." field val))))

(defun joshua-resolve-entity-ref (val cluster-id &key (field "ref"))
  "Resolve VAL to a QID, decoding Joshua external cluster--slug symbols back to cluster#slug."
  (if (and (consp val) (eq (first val) :sym))
      (let* ((text (string-downcase (second val)))
             (sep (search "--" text)))
        (if (and sep (> sep 0) (< (+ sep 2) (length text)))
            (let ((left (subseq text 0 sep))
                  (right (subseq text (+ sep 2))))
              (if (and (valid-cluster-id-p left) (valid-slug-p right))
                  (make-qid left right)
                  (resolve-ref text cluster-id :field field)))
            (resolve-ref text cluster-id :field field)))
      (resolve-ref (joshua-sexp->string val field) cluster-id :field field)))

(defun joshua-sexp->object-ref (val cluster-id)
  (cond
    ((eq val :absent) (make-absent-object))
    ((and (consp val) (eq (first val) :absent) (null (rest val))) (make-absent-object))
    ((and (consp val) (eq (first val) :entity))
     (make-entity-object (joshua-resolve-entity-ref (second val) cluster-id :field "object.entity")))
    ((and (consp val) (eq (first val) :literal))
     (let* ((lval (second val))
            (raw-dt (third val))
            (dt (when raw-dt
                  (parse-vocab 'literal-datatype (joshua-sexp->string raw-dt "object.datatype")
                               :field "object.datatype"))))
       (make-literal-object (if (and (consp lval) (eq (first lval) :sym)) (second lval) lval) dt)))
    ((and (consp val) (eq (first val) :sym))
     (make-entity-object (joshua-resolve-entity-ref val cluster-id :field "object")))
    ((stringp val)
     (if (valid-qid-p val)
         (make-entity-object val)
         (make-literal-object val :string)))
    ((integerp val) (make-literal-object val :integer))
    ((realp val) (make-literal-object val :decimal))
    ((or (eq val t) (null val)) (make-literal-object val :boolean))
    (t (invalid "object" "Unsupported Joshua derivation object form ~S." val))))

(defun joshua-sexp->id-list (val field)
  (cond ((null val) '())
        ((listp val)
         (mapcar (lambda (item) (joshua-sexp->string item field)) val))
        (t (invalid field "Expected a list of antecedent IDs for ~A, got ~S." field val))))

(defun parse-joshua-derivations (source cluster-id)
  "Parse Lisp S-expression Joshua derivation records (:derived :subject ... :predicate ... :object ...
:rule ... :antecedents (...) :out-antecedents (...) :confidence ...) from string or stream SOURCE."
  (let* ((raw-forms (read-sexp-forms source))
         ;; Also accept a single wrapped list of (:derived ...) forms
         (forms (if (and (= 1 (length raw-forms))
                         (consp (first raw-forms))
                         (consp (first (first raw-forms)))
                         (eq (first (first (first raw-forms))) :derived))
                    (first raw-forms)
                    raw-forms))
         (parsed '()))
    (unless forms
      (invalid "joshua-derivations" "No (:derived ...) records found in input."))
    (dolist (form forms (nreverse parsed))
      (unless (and (consp form) (eq (first form) :derived))
        (invalid "joshua-derivations" "Expected a (:derived ...) form, got ~S." form))
      (let ((plist (rest form)))
        (unless (evenp (length plist))
          (invalid "joshua-derivations" "Malformed plist in ~S." form))
        (let* ((subj-raw (getf plist :subject))
               (pred-raw (getf plist :predicate))
               (obj-present (not (null (get-properties plist '(:object)))))
               (obj-raw (getf plist :object))
               (rule-raw (or (getf plist :rule) (getf plist :rule-name) "joshua-derivation"))
               (ants (joshua-sexp->id-list (getf plist :antecedents) "antecedents"))
               (out-ants (joshua-sexp->id-list (getf plist :out-antecedents) "out_antecedents"))
               (conf (getf plist :confidence 1))
               (source-ref (getf plist :source-ref)))
          (unless subj-raw
            (invalid "subject" "Derivation record is missing :subject."))
          (unless pred-raw
            (invalid "predicate" "Derivation record is missing :predicate."))
          (unless obj-present
            (invalid "object" "Derivation record is missing :object."))
          (unless (and (realp conf) (<= 0 conf 1))
            (invalid "confidence" "Derivation :confidence ~S is not in [0, 1]." conf))
          (let* ((subject (joshua-resolve-entity-ref subj-raw cluster-id :field "subject"))
                 (predicate (check-slug (joshua-sexp->string pred-raw "predicate") :field "predicate"))
                 (object (joshua-sexp->object-ref obj-raw cluster-id))
                 (rule-name (joshua-sexp->string rule-raw "rule"))
                 (eff-source (if source-ref
                                 (joshua-sexp->string source-ref "source_ref")
                                 (format nil "joshua:~A" rule-name))))
            (push (list :subject subject
                        :predicate predicate
                        :object object
                        :rule rule-name
                        :antecedents ants
                        :out-antecedents out-ants
                        :confidence conf
                        :source-ref eff-source)
                  parsed)))))))
