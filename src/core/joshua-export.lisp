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
         (non-absent-preds (make-hash-table :test 'equal))
         (has-absent nil))
    (dolist (e entities) (setf (gethash (entity-qid e) entities-by-qid) e))
    (dolist (pd (snapshot-predicate-defs prepared))
      (setf (gethash (predicate-def-slug pd) pdefs-by-slug) pd))
    (dolist (f facts)
      (if (absent-object-p (fact-object f))
          (setf has-absent t)
          (setf (gethash (fact-predicate f) non-absent-preds) t)))
    ;; Also include declared predicate-defs so schemas are complete even on sparse snapshots
    (dolist (pd (snapshot-predicate-defs prepared))
      (setf (gethash (predicate-def-slug pd) non-absent-preds) t))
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
      (when has-absent
        (format stream "(define-predicate absent-fact (subject predicate)~%  (no-variables-in-data-mixin ~A))~%~%"
                model))
      ;; Domain predicates
      (dolist (slug pred-slugs)
        (multiple-value-bind (dom rng)
            (joshua-infer-predicate-signature slug (gethash slug pdefs-by-slug) facts entities-by-qid)
          (format stream "(define-predicate ~A (~A ~A)~%  (no-variables-in-data-mixin ~A))~%~%"
                  (joshua-sanitize-symbol slug "pred") dom rng model)))
      ;; Assertion function
      (format stream "(defun assert-cartulary-graph (&key (clear-database t))~%")
      (format stream "  (when clear-database~%    (clear t nil))~%")
      (dolist (e entities)
        (let ((esym (joshua-entity-symbol (entity-qid e) cid))
              (tsym (joshua-sanitize-symbol (or (entity-type-slug e) (vocab-string (entity-meta-kind e))) "general"))
              (label (or (entity-canonical-name e) (entity-slug e))))
          (format stream "  (tell [nh-entity ~A ~A ~A] :justification :premise)~%"
                  esym tsym (joshua-lisp-string label encoding))))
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
