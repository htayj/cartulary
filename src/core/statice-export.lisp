(in-package #:cartulary.core)

;;; Native Statice 466 logical dump exporter (:reified-466 and :domain-466 profiles).
;;; Emits exact Open Genera 8.5 / Statice 466 statice-model:dump-database syntax:
;;;   (:DOMAIN ...), (:COMMIT-DOMAINS), (:RELATION ...), (:INDEX ...),
;;;   (:ENTITY ...), (:RELATION-DATA ...), %%$sdinfo, %%$areas, %$<TYPE>-<SLOT>.

(defparameter *statice-primitive-dump-types*
  '((:string . "STRING")
    (:integer . "LISP:INTEGER")
    (:boolean . "SCL:BOOLEAN")
    (:single-float . "LISP:SINGLE-FLOAT")
    (:double-float . "LISP:DOUBLE-FLOAT")
    (:symbol . "SYMBOL")))

(defun statice-primitive-type-p (type-spec)
  (and (keywordp type-spec) (assoc type-spec *statice-primitive-dump-types*)))

(defun statice-dump-type-name (type-spec)
  (or (cdr (assoc type-spec *statice-primitive-dump-types*))
      (error "Unknown Statice primitive type ~S." type-spec)))

(defun statice-sanitize-name (text &optional (prefix "T-"))
  "Convert TEXT into an uppercase ASCII Statice identifier [A-Z0-9-]."
  (let* ((raw (with-output-to-string (out)
                (loop for c across (or text "")
                      for up = (char-upcase c)
                      do (cond ((or (char<= #\A up #\Z) (char<= #\0 up #\9) (char= up #\-))
                                (write-char up out))
                               ((or (char= up #\_) (char= up #\/) (char= up #\.) (char= up #\@)
                                    (char= up #\Space))
                                (write-char #\- out))
                               (t (write-char #\- out))))))
         (trimmed (string-trim "-" raw)))
    (cond ((zerop (length trimmed)) (concatenate 'string prefix "UNNAMED"))
          ((digit-char-p (char trimmed 0)) (concatenate 'string prefix trimmed))
          (t trimmed))))

(defun statice-lisp-string (text encoding)
  (let ((s (encode-export-string (or text "") encoding :strip-controls t)))
    (with-output-to-string (out)
      (write-char #\" out)
      (loop for c across s
            do (when (or (char= c #\\) (char= c #\"))
                 (write-char #\\ out))
               (write-char c out))
      (write-char #\" out))))

(defun statice-single-float-literal (val)
  (let* ((f (coerce val 'single-float))
         (*read-default-float-format* 'double-float)
         (s (format nil "~S" f)))
    ;; SBCL prints single-floats with 'f' exponent when *read-default-float-format* is double-float.
    (cond ((or (find #\f s) (find #\F s)) s)
          ((find #\. s) (concatenate 'string s "f0"))
          (t (concatenate 'string s ".0f0")))))

(defun statice-format-value (val type-spec domain-names encoding)
  "Format VAL according to Statice 466 model-dumper / datatypes.lisp conventions."
  (cond
    ((and (stringp type-spec) (gethash type-spec domain-names))
     (if (or (null val) (eql val 0))
         "0"
         (format nil "~D" val)))
    ((eq type-spec :boolean)
     (cond ((eq val :null) "STATICE-MODEL::THE-NULL-VALUE")
           ((eq val t) "T")
           ((or (null val) (eq val :false)) "NIL")
           (t (error "Invalid boolean value ~S for Statice dump." val))))
    ((eq type-spec :string)
     (if (or (null val) (eq val :null))
         "NIL"
         (statice-lisp-string val encoding)))
    ((eq type-spec :integer)
     (if (or (null val) (eq val :null))
         "NIL"
         (format nil "~D" val)))
    ((eq type-spec :single-float)
     (if (or (null val) (eq val :null))
         "NIL"
         (statice-single-float-literal val)))
    ((eq type-spec :symbol)
     (if (or (null val) (eq val :null))
         "NIL"
         (format nil "(~A ~A)"
                 (statice-lisp-string (first val) encoding)
                 (statice-lisp-string (second val) encoding))))
    (t (error "Unsupported Statice attribute type ~S." type-spec))))

(defparameter *statice-uid-namespace*
  (uuid:make-v5-uuid uuid:+namespace-url+ "urn:cartulary:statice-466-uid"))

(defun statice-u32-be (bytes offset)
  (logior (ash (aref bytes offset) 24)
          (ash (aref bytes (+ offset 1)) 16)
          (ash (aref bytes (+ offset 2)) 8)
          (aref bytes (+ offset 3))))

(defun statice-deterministic-uid (key used-uids)
  "Derive 3 deterministic positive 31-bit Statice UID words (matching VLM non-negative UID invariant)."
  (let* ((bytes (uuid:uuid-to-byte-array (uuid:make-v5-uuid *statice-uid-namespace* key)))
         (w1 (let ((v (logand (statice-u32-be bytes 0) #x7FFFFFFF))) (if (zerop v) 1 v)))
         (w2 (let ((v (logand (statice-u32-be bytes 4) #x7FFFFFFF))) (if (zerop v) 1 v)))
         (w3 (let ((v (logand (statice-u32-be bytes 8) #x7FFFFFFF))) (if (zerop v) 1 v)))
         (uid (list w1 w2 w3)))
    (loop while (gethash uid used-uids)
          do (setf w3 (let ((v (logand (1+ w3) #x7FFFFFFF))) (if (zerop v) 1 v))
                   uid (list w1 w2 w3)))
    (setf (gethash uid used-uids) t)
    uid))

;;; Schema dump emitter (shared between :reified-466 and :domain-466)

(defun emit-statice-schema-forms (specs domain-names stream encoding)
  "Emit (:DOMAIN ...), (:COMMIT-DOMAINS), (:RELATION ...), and (:INDEX ...) forms."
  (let ((relations '())
        (indexes '()))
    ;; 1. Domains
    (dolist (spec specs)
      (let* ((name (getf spec :name))
             (parents (getf spec :parents))
             (parents-str (format nil "~{~A~^ ~}"
                                  (mapcar (lambda (p) (statice-lisp-string p encoding)) parents))))
        (format stream "(:DOMAIN (~A 1 T (~A)))~%"
                (statice-lisp-string name encoding) parents-str)))
    (write-line "(:COMMIT-DOMAINS)" stream)
    ;; 2. Functional-database metadata relations
    (push "(:RELATION \"%%$sdinfo\" 1 T ((\"name\" SYMBOL NIL NIL NIL NIL NIL)))" relations)
    (push "(:RELATION \"%%$areas\" 1 T ((\"name\" SYMBOL NIL NIL NIL NIL NIL) (\"number\" LISP:INTEGER NIL NIL NIL NIL NIL)))" relations)
    ;; 3. Entity type relations, binary set-of relations, and indexes (NEVER indexing SCL:BOOLEAN!)
    (dolist (spec specs)
      (let* ((tname (getf spec :name))
             (type-rel-atts (list (format nil "(\"%$OF\" ~A T T NIL NIL NIL)"
                                          (statice-lisp-string tname encoding))))
             (binary-rels '()))
        (dolist (attr (getf spec :attrs))
          (destructuring-bind (slot-name type-spec &rest opts) attr
            (let* ((unique-p (getf opts :unique))
                   (no-nulls-p (getf opts :no-nulls))
                   (index-p (getf opts :index))
                   (inv-index-p (getf opts :inverse-index))
                   (inv-index-exact-p (getf opts :inverse-index-exact)))
              (if (and (consp type-spec) (eq (first type-spec) :set-of))
                  (let* ((elem (second type-spec))
                         (is-domain (and (stringp elem) (gethash elem domain-names)))
                         (is-bool (eq elem :boolean))
                         (rel-name (format nil "%$~A-~A" tname slot-name))
                         (of-group-idx (if index-p "T" "NIL"))
                         (uniq-str (if unique-p "T" "NIL"))
                         (is-group-idx (if (and is-domain inv-index-p) "T" "NIL"))
                         (elem-dump (if is-domain
                                        (statice-lisp-string elem encoding)
                                        (statice-dump-type-name elem))))
                    (push (format nil "(:RELATION ~A 1 T ((\"OF\" ~A NIL NIL ~A NIL NIL) (\"IS\" ~A ~A NIL ~A NIL T)))"
                                  (statice-lisp-string rel-name encoding)
                                  (statice-lisp-string tname encoding)
                                  of-group-idx
                                  elem-dump uniq-str is-group-idx)
                          binary-rels)
                    ;; Statice 466 forbids indexing SCL:BOOLEAN
                    (when (and (not is-domain) (not is-bool) inv-index-p)
                      (push (format nil "(:INDEX ~A ~A NIL (\"IS\"))"
                                    (statice-lisp-string rel-name encoding) uniq-str)
                            indexes))
                    (when (and (not is-domain) (not is-bool) inv-index-exact-p)
                      (push (format nil "(:INDEX ~A ~A T (\"IS\"))"
                                    (statice-lisp-string rel-name encoding) uniq-str)
                            indexes)))
                  (let* ((is-domain (and (stringp type-spec) (gethash type-spec domain-names)))
                         (is-bool (eq type-spec :boolean))
                         (att-dump (if is-domain
                                       (statice-lisp-string type-spec encoding)
                                       (statice-dump-type-name type-spec)))
                         (uniq-str (if unique-p "T" "NIL"))
                         (group-idx (if (and is-domain inv-index-p) "T" "NIL"))
                         (del-null (if is-domain "T" "NIL"))
                         (no-nulls-str (if no-nulls-p "T" "NIL")))
                    (push (format nil "(~A ~A ~A NIL ~A ~A ~A)"
                                  (statice-lisp-string slot-name encoding)
                                  att-dump uniq-str group-idx del-null no-nulls-str)
                          type-rel-atts)
                    ;; Statice 466 forbids indexing SCL:BOOLEAN
                    (when (and (not is-domain) (not is-bool) inv-index-p)
                      (push (format nil "(:INDEX ~A ~A NIL (~A))"
                                    (statice-lisp-string tname encoding)
                                    uniq-str
                                    (statice-lisp-string slot-name encoding))
                            indexes))
                    (when (and (not is-domain) (not is-bool) inv-index-exact-p)
                      (push (format nil "(:INDEX ~A ~A T (~A))"
                                    (statice-lisp-string tname encoding)
                                    uniq-str
                                    (statice-lisp-string slot-name encoding))
                            indexes)))))))
        (push (format nil "(:RELATION ~A 1 NIL (~{~A~^ ~}))"
                      (statice-lisp-string tname encoding)
                      (nreverse type-rel-atts))
              relations)
        (dolist (brel (nreverse binary-rels))
          (push brel relations))))
    (dolist (r (nreverse relations)) (write-line r stream))
    (dolist (idx (nreverse indexes)) (write-line idx stream))))

(defun statice-truncate-display (text &optional (limit 96))
  (if (<= (length text) limit)
      text
      (concatenate 'string (subseq text 0 (- limit 3)) "...")))

(defun statice-decode-fact-object (obj encoding)
  "Decode Cartulary fact object ref into a plist for Statice NH-FACT / EXTENSION-FACT."
  (cond
    ((entity-object-p obj)
     (let ((qid (object-qid obj)))
       (list :kind "entity"
             :entity-qid qid
             :string nil :integer nil :float nil :boolean :null
             :absent nil :datatype nil :display qid)))
    ((absent-object-p obj)
     (list :kind "absent"
           :entity-qid nil
           :string nil :integer nil :float nil :boolean :null
           :absent t :datatype nil :display "<absent>"))
    (t
     (let ((val (object-literal-value obj))
           (dt (object-literal-datatype obj)))
       (cond
         ((or (eq dt :integer) (and (null dt) (integerp val)))
          (list :kind "literal:integer"
                :entity-qid nil
                :string nil :integer val :float nil :boolean :null
                :absent nil :datatype "integer" :display (format nil "~D" val)))
         ((or (eq dt :decimal) (and (null dt) (realp val) (not (integerp val))))
          (let ((s (format nil "~A" val)))
            (list :kind "literal:decimal"
                  :entity-qid nil
                  :string s :integer nil :float (coerce val 'single-float) :boolean :null
                  :absent nil :datatype "decimal" :display (statice-truncate-display s))))
         ((or (eq dt :boolean) (and (null dt) (or (eq val t) (null val))))
          (let ((b (and val t)))
            (list :kind "literal:boolean"
                  :entity-qid nil
                  :string nil :integer nil :float nil :boolean b
                  :absent nil :datatype "boolean" :display (if b "true" "false"))))
         ((or (eq dt :string) (and (null dt) (stringp val)))
          (let ((s (encode-export-string (if (stringp val) val (json-string val)) encoding :strip-controls t)))
            (list :kind "literal:string"
                  :entity-qid nil
                  :string s :integer nil :float nil :boolean :null
                  :absent nil :datatype "string" :display (statice-truncate-display s))))
         (t
          (let* ((dt-str (if dt (vocab-string dt) "json"))
                 (raw (if (stringp val) val (json-string val)))
                 (s (encode-export-string raw encoding :strip-controls t)))
            (list :kind (format nil "literal:~A" dt-str)
                  :entity-qid nil
                  :string s :integer nil :float nil :boolean :null
                  :absent nil :datatype dt-str :display (statice-truncate-display s)))))))))

;;; Profile 1: :reified-466 (exact Statice 466 normalized reified-graph schema)

(defparameter *reified-466-specs*
  '((:name "NH-CLUSTER" :parents ()
     :attrs (("CLUSTER-ID" :string :unique t :no-nulls t :inverse-index-exact t)
             ("PREFIX" :string)
             ("LAYER-KIND" :string :no-nulls t)
             ("GATE-STATUS" :string :no-nulls t)
             ("DESCRIPTION" :string)
             ("VERSION" :integer :no-nulls t)
             ("LAST-COMMIT" :string)
             ("PARENT-REVISION" :string)
             ("CREATED-AT" :string)
             ("IMPORTS" (:set-of :string))))
    (:name "NH-SCHEMA-CARD" :parents ()
     :attrs (("TYPE-SLUG" :string :unique t :no-nulls t :inverse-index-exact t)
             ("CLUSTER" "NH-CLUSTER" :no-nulls t :inverse-index t)
             ("META-KIND" :string :no-nulls t :inverse-index t)
             ("PARENT-CARD" "NH-SCHEMA-CARD" :inverse-index t)
             ("UPDATED-AT" :string)
             ("EXPECTED-PREDICATES" (:set-of :string) :index t)))
    (:name "NH-PREDICATE-DEF" :parents ()
     :attrs (("SLUG" :string :unique t :no-nulls t :inverse-index-exact t)
             ("CLUSTER" "NH-CLUSTER" :no-nulls t :inverse-index t)
             ("DECLARED-P" :boolean :no-nulls t)
             ("VALUE-KIND" :string)
             ("CARDINALITY" :string)
             ("DESCRIPTION" :string)
             ("INVERSE-SLUG" :string)))
    (:name "NH-SOURCE-ANCHOR" :parents ()
     :attrs (("ANCHOR-ID" :string :unique t :no-nulls t :inverse-index-exact t)
             ("ANCHOR-KEY" :string :unique t :no-nulls t :inverse-index-exact t)
             ("CLUSTER" "NH-CLUSTER" :no-nulls t)
             ("KIND" :string :no-nulls t :inverse-index t)
             ("LOCATOR" :string :no-nulls t)
             ("TITLE" :string)
             ("COVERAGE-STATUS" :string :no-nulls t :inverse-index t)
             ("SCOPE-RATIONALE" :string)))
    (:name "NH-ANCHOR-BATCH" :parents ()
     :attrs (("BATCH-KEY" :string :unique t :no-nulls t :inverse-index-exact t)
             ("ANCHOR-COUNT" :integer :no-nulls t)
             ("ANCHORS" (:set-of "NH-SOURCE-ANCHOR") :index t :inverse-index t)))
    (:name "NH-ENTITY" :parents ()
     :attrs (("QID" :string :unique t :no-nulls t :inverse-index-exact t)
             ("SLUG" :string :unique t :no-nulls t :inverse-index-exact t)
             ("CLUSTER" "NH-CLUSTER" :no-nulls t)
             ("CANONICAL-NAME" :string :inverse-index t)
             ("ENTITY-TYPE" :string :inverse-index t)
             ("SCHEMA-CARD" "NH-SCHEMA-CARD" :inverse-index t)
             ("META-KIND" :string :no-nulls t :inverse-index t)
             ("SUMMARY" :string)
             ("ALIASES" (:set-of :string) :index t)
             ("IS-STUB" :boolean :no-nulls t)
             ("CREATED-AT" :string)
             ("CREATED-BY" :string)))
    (:name "NH-FACT" :parents ()
     :attrs (("FACT-ID" :string :unique t :no-nulls t :inverse-index-exact t)
             ("CLUSTER" "NH-CLUSTER" :no-nulls t)
             ("SUBJECT" "NH-ENTITY" :no-nulls t :inverse-index t)
             ("PREDICATE" :string :no-nulls t)
             ("PREDICATE-DEF" "NH-PREDICATE-DEF" :no-nulls t :inverse-index t)
             ("OBJECT-KIND" :string :no-nulls t)
             ("OBJECT-ENTITY" "NH-ENTITY" :inverse-index t)
             ("OBJECT-STRING" :string)
             ("OBJECT-INTEGER" :integer)
             ("OBJECT-BOOLEAN" :boolean)
             ("OBJECT-ABSENT" :boolean :no-nulls t)
             ("OBJECT-DATATYPE" :string)
             ("OBJECT-DISPLAY" :string :no-nulls t)
             ("STATUS" :string :no-nulls t)
             ("CONFIDENCE" :single-float :no-nulls t)
             ("SOURCE-REF" :string)
             ("ASSERTED-BY" :string)
             ("CREATED-AT" :string)
             ("RETRACTED-AT" :string)
             ("RETRACTION-CAUSE" :string)
             ("ANCHOR-BATCH" "NH-ANCHOR-BATCH" :inverse-index t)
             ("JUSTIFICATION-ID" :string)
             ("JUSTIFICATION-SUPPORT" :string)))
    (:name "NH-JUSTIFICATION" :parents ()
     :attrs (("JUSTIFICATION-ID" :string :unique t :no-nulls t :inverse-index-exact t)
             ("FACT" "NH-FACT" :no-nulls t :inverse-index t)
             ("SUPPORT" :string :no-nulls t)
             ("RULE-NAME" :string)
             ("DETAIL" :string)
             ("CREATED-AT" :string)
             ("ANTECEDENTS" (:set-of "NH-FACT") :index t)))))

(defun make-domain-name-set (specs)
  (let ((ht (make-hash-table :test 'equal)))
    (dolist (spec specs ht)
      (setf (gethash (getf spec :name) ht) t))))

(defun write-statice-reified-466 (prepared meta stream)
  (let* ((encoding (getf meta :encoding))
         (dedup-anchors (getf meta :dedup-anchors))
         (inlined-justs (getf meta :inlined-justifications))
         (cluster (snapshot-cluster prepared))
         (cid (cluster-id cluster))
         (schema-name (format nil "CARTULARY-~A" (statice-sanitize-name cid)))
         (pkg-name "CARTULARY-GRAPH")
         (specs *reified-466-specs*)
         (domain-names (make-domain-name-set specs))
         (schema-cards (stable-sort (copy-list (snapshot-schema-cards prepared))
                                    #'string< :key #'schema-card-type-slug))
         (facts (stable-sort (copy-list (snapshot-facts prepared))
                             (lambda (a b)
                               (or (string< (fact-subject a) (fact-subject b))
                                   (and (string= (fact-subject a) (fact-subject b))
                                        (or (string< (fact-predicate a) (fact-predicate b))
                                            (and (string= (fact-predicate a) (fact-predicate b))
                                                 (string< (fact-id a) (fact-id b)))))))))
         (declared-pdefs (make-hash-table :test 'equal))
         (all-pred-slugs-set (make-hash-table :test 'equal))
         (anchors (stable-sort (copy-list (snapshot-anchors prepared))
                               (lambda (a b)
                                 (or (string< (source-anchor-anchor-key a) (source-anchor-anchor-key b))
                                     (and (string= (source-anchor-anchor-key a) (source-anchor-anchor-key b))
                                          (string< (source-anchor-id a) (source-anchor-id b)))))))
         (anchor-by-id (make-hash-table :test 'equal))
         (entities-by-qid (make-hash-table :test 'equal))
         (justs (stable-sort (copy-list (snapshot-justifications prepared))
                             #'string< :key #'justification-id))
         (next-rid 1000)
         (used-uids (make-hash-table :test 'equal))
         (entity-forms '())
         (data-forms '()))
    (dolist (pd (snapshot-predicate-defs prepared))
      (setf (gethash (predicate-def-slug pd) declared-pdefs) pd
            (gethash (predicate-def-slug pd) all-pred-slugs-set) t))
    (dolist (f facts)
      (setf (gethash (fact-predicate f) all-pred-slugs-set) t))
    (dolist (a anchors)
      (setf (gethash (source-anchor-id a) anchor-by-id) a))
    (dolist (e (snapshot-entities prepared))
      (setf (gethash (entity-qid e) entities-by-qid) e))
    ;; Ensure every entity referenced by a fact exists as an NH-ENTITY (synthesizing stubs for external/delta refs)
    (dolist (f facts)
      (dolist (qid (cons (fact-subject f)
                         (when (entity-object-p (fact-object f))
                           (list (object-qid (fact-object f))))))
        (unless (gethash qid entities-by-qid)
          (multiple-value-bind (ecid eslug) (parse-qid qid)
            (setf (gethash qid entities-by-qid)
                  (make-entity :cluster-id ecid :slug eslug :stub-p t))))))
    ;; Build anchor batches (unless :omit); filter to anchors present in anchor-by-id
    (multiple-value-bind (anchor-batches fact-to-batch)
        (if (eq dedup-anchors :omit)
            (values nil nil)
            (let ((filtered-facts
                    (loop for f in facts
                          for valid-aids = (remove-if-not (lambda (aid) (gethash aid anchor-by-id))
                                                          (fact-anchor-ids f))
                          when valid-aids
                            collect (if (= (length valid-aids) (length (fact-anchor-ids f)))
                                        f
                                        (let ((copy (allocate-instance (class-of f))))
                                          (dolist (field (record-spec-fields (record-spec-for f)) copy)
                                            (let ((slot (field-slot field)))
                                              (setf (slot-value copy slot)
                                                    (if (eq slot 'anchor-ids) valid-aids (slot-value f slot))))))))))
              (build-anchor-batches filtered-facts)))
      (let* ((all-pred-slugs (sort (alexandria:hash-table-keys all-pred-slugs-set) #'string<))
             (entities (sort (alexandria:hash-table-values entities-by-qid) #'string< :key #'entity-qid))
             (cluster-rid nil)
             (card-rids (make-hash-table :test 'equal))
             (pred-rids (make-hash-table :test 'equal))
             (anchor-rids (make-hash-table :test 'equal))
             (batch-rids (make-hash-table :test 'equal))
             (ent-rids (make-hash-table :test 'equal))
             (fact-rids (make-hash-table :test 'equal))
             (just-rids (make-hash-table :test 'equal)))
        (labels ((alloc-entity (domain key)
                   (let* ((rid next-rid)
                          (uid (statice-deterministic-uid (format nil "~A|~A|~A" schema-name domain key)
                                                          used-uids)))
                     (incf next-rid)
                     (push (format nil "(:ENTITY (~A ~D ~D ~D ~D NIL))"
                                   (statice-lisp-string domain encoding)
                                   rid (first uid) (second uid) (third uid))
                           entity-forms)
                     rid))
                 (fv (val type-spec)
                   (statice-format-value val type-spec domain-names encoding))
                 (emit-row (rel vals)
                   (push (format nil "(:RELATION-DATA ~A NIL (~{~A~^ ~}))"
                                 (statice-lisp-string rel encoding) vals)
                         data-forms)))
          ;; Allocate all entities
          (setf cluster-rid (alloc-entity "NH-CLUSTER" cid))
          (dolist (sc schema-cards)
            (setf (gethash (schema-card-type-slug sc) card-rids)
                  (alloc-entity "NH-SCHEMA-CARD" (schema-card-type-slug sc))))
          (dolist (slug all-pred-slugs)
            (setf (gethash slug pred-rids) (alloc-entity "NH-PREDICATE-DEF" slug)))
          (dolist (a anchors)
            (setf (gethash (source-anchor-id a) anchor-rids)
                  (alloc-entity "NH-SOURCE-ANCHOR" (source-anchor-id a))))
          (loop for (bkey . nil) in anchor-batches
                do (setf (gethash bkey batch-rids) (alloc-entity "NH-ANCHOR-BATCH" bkey)))
          (dolist (e entities)
            (setf (gethash (entity-qid e) ent-rids) (alloc-entity "NH-ENTITY" (entity-qid e))))
          (dolist (f facts)
            (setf (gethash (fact-id f) fact-rids) (alloc-entity "NH-FACT" (fact-id f))))
          (dolist (j justs)
            (when (gethash (justification-fact-id j) fact-rids)
              (setf (gethash (justification-id j) just-rids)
                    (alloc-entity "NH-JUSTIFICATION" (justification-id j)))))
          ;; Metadata relation-data
          (emit-row "%%$sdinfo" (list (fv (list schema-name pkg-name) :symbol)))
          (emit-row "%%$areas" (list (fv '("NIL" "LISP") :symbol) (fv 1 :integer)))
          ;; NH-CLUSTER
          (emit-row "NH-CLUSTER"
                    (list (fv cluster-rid "NH-CLUSTER")
                          (fv cid :string)
                          (fv (cluster-prefix cluster) :string)
                          (fv (vocab-string (cluster-layer-kind cluster)) :string)
                          (fv (vocab-string (cluster-gate-status cluster)) :string)
                          (fv (cluster-description cluster) :string)
                          (fv (cluster-version cluster) :integer)
                          (fv (cluster-last-commit cluster) :string)
                          (fv (cluster-parent-revision-id cluster) :string)
                          (fv (cluster-created-at cluster) :string)))
          (dolist (imp (sort (remove-duplicates (copy-list (cluster-imported-cluster-ids cluster)) :test #'string=)
                             #'string<))
            (emit-row "%$NH-CLUSTER-IMPORTS" (list (fv cluster-rid "NH-CLUSTER") (fv imp :string))))
          ;; NH-SCHEMA-CARD
          (dolist (sc schema-cards)
            (let* ((rid (gethash (schema-card-type-slug sc) card-rids))
                   (parent-slug (schema-card-parent-type-slug sc))
                   (parent-rid (if parent-slug (or (gethash parent-slug card-rids) 0) 0)))
              (emit-row "NH-SCHEMA-CARD"
                        (list (fv rid "NH-SCHEMA-CARD")
                              (fv (schema-card-type-slug sc) :string)
                              (fv cluster-rid "NH-CLUSTER")
                              (fv (vocab-string (schema-card-meta-kind sc)) :string)
                              (fv parent-rid "NH-SCHEMA-CARD")
                              (fv (schema-card-updated-at sc) :string)))
              (dolist (ep (sort (remove-duplicates (copy-list (schema-card-expected-predicates sc)) :test #'string=)
                                #'string<))
                (emit-row "%$NH-SCHEMA-CARD-EXPECTED-PREDICATES"
                          (list (fv rid "NH-SCHEMA-CARD") (fv ep :string))))))
          ;; NH-PREDICATE-DEF
          (dolist (slug all-pred-slugs)
            (let ((rid (gethash slug pred-rids))
                  (pd (gethash slug declared-pdefs)))
              (emit-row "NH-PREDICATE-DEF"
                        (list (fv rid "NH-PREDICATE-DEF")
                              (fv slug :string)
                              (fv cluster-rid "NH-CLUSTER")
                              (fv (if pd t nil) :boolean)
                              (fv (and pd (vocab-string (predicate-def-value-kind pd))) :string)
                              (fv (and pd (vocab-string (predicate-def-cardinality pd))) :string)
                              (fv (and pd (predicate-def-description pd)) :string)
                              (fv (and pd (predicate-def-inverse-slug pd)) :string)))))
          ;; NH-SOURCE-ANCHOR
          (dolist (a anchors)
            (let ((rid (gethash (source-anchor-id a) anchor-rids)))
              (emit-row "NH-SOURCE-ANCHOR"
                        (list (fv rid "NH-SOURCE-ANCHOR")
                              (fv (source-anchor-id a) :string)
                              (fv (source-anchor-anchor-key a) :string)
                              (fv cluster-rid "NH-CLUSTER")
                              (fv (vocab-string (source-anchor-kind a)) :string)
                              (fv (source-anchor-locator a) :string)
                              (fv (source-anchor-title a) :string)
                              (fv (vocab-string (source-anchor-coverage-status a)) :string)
                              (fv (source-anchor-scope-rationale a) :string)))))
          ;; NH-ANCHOR-BATCH
          (loop for (bkey . aids) in anchor-batches
                for rid = (gethash bkey batch-rids)
                do (emit-row "NH-ANCHOR-BATCH"
                             (list (fv rid "NH-ANCHOR-BATCH")
                                   (fv bkey :string)
                                   (fv (length aids) :integer)))
                   (dolist (aid aids)
                     (let ((arid (gethash aid anchor-rids)))
                       (when arid
                         (emit-row "%$NH-ANCHOR-BATCH-ANCHORS"
                                   (list (fv rid "NH-ANCHOR-BATCH") (fv arid "NH-SOURCE-ANCHOR")))))))
          ;; NH-ENTITY
          (dolist (e entities)
            (let* ((rid (gethash (entity-qid e) ent-rids))
                   (etype (entity-type-slug e))
                   (card-rid (if etype (or (gethash etype card-rids) 0) 0)))
              (emit-row "NH-ENTITY"
                        (list (fv rid "NH-ENTITY")
                              (fv (entity-qid e) :string)
                              (fv (entity-slug e) :string)
                              (fv cluster-rid "NH-CLUSTER")
                              (fv (entity-canonical-name e) :string)
                              (fv etype :string)
                              (fv card-rid "NH-SCHEMA-CARD")
                              (fv (vocab-string (entity-meta-kind e)) :string)
                              (fv (entity-summary e) :string)
                              (fv (if (entity-stub-p e) t nil) :boolean)
                              (fv (entity-created-at e) :string)
                              (fv (entity-created-by e) :string)))
              (let ((seen (make-hash-table :test 'equal)))
                (dolist (al (entity-aliases e))
                  (let ((norm-al (encode-export-string al encoding :strip-controls t)))
                    (unless (gethash norm-al seen)
                      (setf (gethash norm-al seen) t)
                      (emit-row "%$NH-ENTITY-ALIASES"
                                (list (fv rid "NH-ENTITY") (fv norm-al :string)))))))))
          ;; NH-FACT
          (dolist (f facts)
            (let* ((fid (fact-id f))
                   (rid (gethash fid fact-rids))
                   (odata (statice-decode-fact-object (fact-object f) encoding))
                   (obj-ent-qid (getf odata :entity-qid))
                   (obj-ent-rid (if obj-ent-qid (or (gethash obj-ent-qid ent-rids) 0) 0))
                   (bkey (and fact-to-batch (gethash fid fact-to-batch)))
                   (batch-rid (if bkey (or (gethash bkey batch-rids) 0) 0))
                   (inlined (and inlined-justs (gethash fid inlined-justs))))
              (emit-row "NH-FACT"
                        (list (fv rid "NH-FACT")
                              (fv fid :string)
                              (fv cluster-rid "NH-CLUSTER")
                              (fv (gethash (fact-subject f) ent-rids) "NH-ENTITY")
                              (fv (fact-predicate f) :string)
                              (fv (gethash (fact-predicate f) pred-rids) "NH-PREDICATE-DEF")
                              (fv (getf odata :kind) :string)
                              (fv obj-ent-rid "NH-ENTITY")
                              (fv (getf odata :string) :string)
                              (fv (getf odata :integer) :integer)
                              (fv (getf odata :boolean) :boolean)
                              (fv (if (getf odata :absent) t nil) :boolean)
                              (fv (getf odata :datatype) :string)
                              (fv (getf odata :display) :string)
                              (fv (vocab-string (fact-status f)) :string)
                              (fv (fact-confidence f) :single-float)
                              (fv (fact-source-ref f) :string)
                              (fv (fact-asserted-by f) :string)
                              (fv (fact-created-at f) :string)
                              (fv (fact-retracted-at f) :string)
                              (fv (fact-retraction-cause f) :string)
                              (fv batch-rid "NH-ANCHOR-BATCH")
                              (fv (and inlined (justification-id inlined)) :string)
                              (fv (and inlined (vocab-string (justification-support inlined))) :string)))))
          ;; NH-JUSTIFICATION
          (dolist (j justs)
            (let ((rid (gethash (justification-id j) just-rids))
                  (frid (gethash (justification-fact-id j) fact-rids)))
              (when (and rid frid)
                (emit-row "NH-JUSTIFICATION"
                          (list (fv rid "NH-JUSTIFICATION")
                                (fv (justification-id j) :string)
                                (fv frid "NH-FACT")
                                (fv (vocab-string (justification-support j)) :string)
                                (fv (justification-rule-name j) :string)
                                (fv (when (justification-detail j) (json-string (justification-detail j))) :string)
                                (fv (justification-created-at j) :string)))
                (dolist (ant (sort (remove-duplicates (copy-list (justification-antecedents j)) :test #'string=)
                                   #'string<))
                  (let ((arid (gethash ant fact-rids)))
                    (when arid
                      (emit-row "%$NH-JUSTIFICATION-ANTECEDENTS"
                                (list (fv rid "NH-JUSTIFICATION") (fv arid "NH-FACT")))))))))
          ;; Stream sections in exact Statice 466 dump order
          (emit-statice-schema-forms specs domain-names stream encoding)
          (dolist (form (nreverse entity-forms)) (write-line form stream))
          (dolist (form (nreverse data-forms)) (write-line form stream)))))))

;;; Profile 2: :domain-466 (synthesized idiomatic Statice domain types + EXTENSION-FACT fallback)

(defparameter *domain-466-reserved-domains* '("NH-ENTITY" "EXTENSION-FACT"))
(defparameter *domain-466-reserved-slots*
  '("QID" "SLUG" "CANONICAL-NAME" "ENTITY-TYPE" "META-KIND" "SUMMARY" "IS-STUB" "ALIASES"))

(defun domain-466-type-name (type-slug)
  (let ((name (statice-sanitize-name type-slug "TYPE-")))
    (if (member name *domain-466-reserved-domains* :test #'string=)
        (concatenate 'string "DOMAIN-" name)
        name)))

(defun domain-466-slot-name (pred-slug)
  (let ((name (statice-sanitize-name pred-slug "P-")))
    (if (member name *domain-466-reserved-slots* :test #'string=)
        (concatenate 'string name "-ATTR")
        name)))

(defun topo-sort-schema-cards (cards)
  "Order schema-cards so parents precede children; break cycles cleanly."
  (let ((by-type (make-hash-table :test 'equal))
        (visited (make-hash-table :test 'equal))
        (visiting (make-hash-table :test 'equal))
        (result '()))
    (dolist (sc cards)
      (setf (gethash (schema-card-type-slug sc) by-type) sc))
    (labels ((visit (sc)
               (let ((ts (schema-card-type-slug sc)))
                 (unless (or (gethash ts visited) (gethash ts visiting))
                   (setf (gethash ts visiting) t)
                   (dolist (parent (schema-card-parents sc))
                     (let ((parent-sc (gethash parent by-type)))
                       (when parent-sc (visit parent-sc))))
                   (remhash ts visiting)
                   (setf (gethash ts visited) t)
                   (push sc result)))))
      (dolist (sc (stable-sort (copy-list cards) #'string< :key #'schema-card-type-slug))
        (visit sc)))
    (nreverse result)))

(defun domain-466-card-ancestors (type-slug cards-by-type)
  "Return ordered list of type-slugs from root card(s) down to TYPE-SLUG (cycle-safe, multi-parent aware)."
  (let ((seen (make-hash-table :test 'equal))
        (order '()))
    (labels ((visit (ts)
               (when (and ts (gethash ts cards-by-type) (not (gethash ts seen)))
                 (setf (gethash ts seen) t)
                 (dolist (p (schema-card-parents (gethash ts cards-by-type)))
                   (visit p))
                 (push ts order))))
      (visit type-slug)
      (nreverse order))))

(defun domain-466-pdef-statice-type (pdef cards-by-type)
  "Map a Cartulary PREDICATE-DEF to (values base-type multi-p)."
  (let* ((multi-p (eq (predicate-def-cardinality pdef) :multi))
         (base (if (eq (predicate-def-value-kind pdef) :entity)
                   (let ((ranges (predicate-def-range-types pdef)))
                     (if (and (= 1 (length ranges)) (gethash (first ranges) cards-by-type))
                         (domain-466-type-name (first ranges))
                         "NH-ENTITY"))
                   (case (predicate-def-literal-datatype pdef)
                     (:integer :integer)
                     (:decimal :single-float)
                     (:boolean :boolean)
                     (otherwise :string)))))
    (values base multi-p)))

(defun domain-466-entity-is-a-p (entity-type target-domain cards-by-type)
  (or (string= target-domain "NH-ENTITY")
      (and entity-type
           (some (lambda (ts) (string= (domain-466-type-name ts) target-domain))
                 (domain-466-card-ancestors entity-type cards-by-type)))))

(defun domain-466-coerce-fact-value (fact base-type entities-by-qid cards-by-type encoding)
  "Attempt to decode FACT's object to match BASE-TYPE. Returns (values ok-p value)."
  (let ((obj (fact-object fact)))
    (cond
      ((absent-object-p obj) (values nil nil))
      ((stringp base-type)
       (if (entity-object-p obj)
           (let* ((target-qid (object-qid obj))
                  (target-ent (gethash target-qid entities-by-qid)))
             (if (and target-ent
                      (domain-466-entity-is-a-p (entity-type-slug target-ent) base-type cards-by-type))
                 (values t target-qid)
                 (values nil nil)))
           (values nil nil)))
      ((literal-object-p obj)
       (let ((val (object-literal-value obj))
             (dt (object-literal-datatype obj)))
         (case base-type
           (:integer
            (if (and (integerp val) (member dt '(nil :integer)))
                (values t val)
                (values nil nil)))
           (:single-float
            (if (and (realp val) (member dt '(nil :decimal :integer)))
                (values t (coerce val 'single-float))
                (values nil nil)))
           (:boolean
            (if (and (or (eq val t) (null val)) (member dt '(nil :boolean)))
                (values t (and val t))
                (values nil nil)))
           (:string
            (if (and (stringp val) (member dt '(nil :string :date)))
                (values t (encode-export-string val encoding :strip-controls t))
                (values nil nil)))
           (otherwise (values nil nil)))))
      (t (values nil nil)))))

(defun write-statice-domain-466 (prepared meta stream)
  (let* ((encoding (getf meta :encoding))
         (cluster (snapshot-cluster prepared))
         (cid (cluster-id cluster))
         (schema-name (format nil "CARTULARY-DOMAIN-~A" (statice-sanitize-name cid)))
         (pkg-name "CARTULARY-DOMAIN")
         (cards (topo-sort-schema-cards (snapshot-schema-cards prepared)))
         (cards-by-type (make-hash-table :test 'equal))
         (pdefs-by-slug (make-hash-table :test 'equal))
         (entities-by-qid (make-hash-table :test 'equal))
         (facts (stable-sort (copy-list (snapshot-facts prepared))
                             (lambda (a b)
                               (or (string< (fact-subject a) (fact-subject b))
                                   (and (string= (fact-subject a) (fact-subject b))
                                        (or (string< (fact-predicate a) (fact-predicate b))
                                            (and (string= (fact-predicate a) (fact-predicate b))
                                                 (string< (fact-id a) (fact-id b)))))))))
         ;; Per-card synthesized slot definitions: type-slug -> list of (pred-slug slot-name base-type multi-p unique-p)
         (card-slots (make-hash-table :test 'equal))
         ;; Effective slot lookup per type-slug -> hash(pred-slug -> (owner-domain slot-name base-type multi-p))
         (type-slot-map (make-hash-table :test 'equal))
         (specs '()))
    (dolist (sc cards)
      (setf (gethash (schema-card-type-slug sc) cards-by-type) sc))
    (dolist (pd (snapshot-predicate-defs prepared))
      (setf (gethash (predicate-def-slug pd) pdefs-by-slug) pd))
    (dolist (e (snapshot-entities prepared))
      (setf (gethash (entity-qid e) entities-by-qid) e))
    ;; Ensure referenced entities exist as stubs in NH-ENTITY
    (dolist (f facts)
      (dolist (qid (cons (fact-subject f)
                         (when (entity-object-p (fact-object f))
                           (list (object-qid (fact-object f))))))
        (unless (gethash qid entities-by-qid)
          (multiple-value-bind (ecid eslug) (parse-qid qid)
            (setf (gethash qid entities-by-qid)
                  (make-entity :cluster-id ecid :slug eslug :stub-p t))))))
    ;; 1. Base NH-ENTITY spec
    (push '(:name "NH-ENTITY" :parents ()
            :attrs (("QID" :string :unique t :no-nulls t :inverse-index-exact t)
                    ("SLUG" :string :unique t :no-nulls t :inverse-index-exact t)
                    ("CANONICAL-NAME" :string :inverse-index t)
                    ("ENTITY-TYPE" :string :inverse-index t)
                    ("META-KIND" :string :no-nulls t :inverse-index t)
                    ("SUMMARY" :string)
                    ("IS-STUB" :boolean :no-nulls t)
                    ("ALIASES" (:set-of :string) :index t)))
          specs)
    ;; 2. Synthesize one domain type per schema-card
    (dolist (sc cards)
      (let* ((ts (schema-card-type-slug sc))
             (dname (domain-466-type-name ts))
             (parent-cards (remove nil (mapcar (lambda (p) (gethash p cards-by-type))
                                               (schema-card-parents sc))))
             (parent-domains (if parent-cards
                                 (mapcar (lambda (pc) (domain-466-type-name (schema-card-type-slug pc)))
                                         parent-cards)
                                 (list "NH-ENTITY")))
             (inherited (make-hash-table :test 'equal))
             (own-slots '())
             (attrs '()))
        (dolist (pc parent-cards)
          (let ((pmap (gethash (schema-card-type-slug pc) type-slot-map)))
            (when pmap
              (maphash (lambda (k v) (setf (gethash k inherited) v)) pmap))))
        (dolist (pred-slug (sort (remove-duplicates (copy-list (schema-card-expected-predicates sc))
                                                    :test #'string=)
                                 #'string<))
          (let ((pd (gethash pred-slug pdefs-by-slug)))
            (when (and pd (not (gethash pred-slug inherited)))
              (multiple-value-bind (base-type multi-p)
                  (domain-466-pdef-statice-type pd cards-by-type)
                (let* ((sname (domain-466-slot-name pred-slug))
                       (is-bool (eq base-type :boolean))
                       (is-domain (stringp base-type))
                       (uniq (and (not multi-p) (predicate-def-unique-p pd) (not is-bool)))
                       (type-spec (if multi-p (list :set-of base-type) base-type))
                       (opts (append (when uniq (list :unique t :inverse-index-exact t))
                                     (when (and multi-p (not is-bool)) (list :index t))
                                     (when (and is-domain (not multi-p)) (list :inverse-index t)))))
                  (push (list pred-slug sname base-type multi-p uniq) own-slots)
                  (push (list* sname type-spec opts) attrs)
                  (setf (gethash pred-slug inherited) (list dname sname base-type multi-p)))))))
        (setf (gethash ts card-slots) (nreverse own-slots)
              (gethash ts type-slot-map) inherited)
        (push (list :name dname :parents parent-domains :attrs (nreverse attrs)) specs)))
    ;; 3. Fallback EXTENSION-FACT spec
    (push '(:name "EXTENSION-FACT" :parents ()
            :attrs (("FACT-ID" :string :unique t :no-nulls t :inverse-index-exact t)
                    ("SUBJECT" "NH-ENTITY" :no-nulls t :inverse-index t)
                    ("PREDICATE" :string :no-nulls t :inverse-index t)
                    ("OBJECT-KIND" :string :no-nulls t)
                    ("OBJECT-ENTITY" "NH-ENTITY" :inverse-index t)
                    ("OBJECT-STRING" :string)
                    ("OBJECT-INTEGER" :integer)
                    ("OBJECT-FLOAT" :single-float)
                    ("OBJECT-BOOLEAN" :boolean)
                    ("OBJECT-ABSENT" :boolean :no-nulls t)
                    ("STATUS" :string :no-nulls t)
                    ("SOURCE-REF" :string)))
          specs)
    (setf specs (nreverse specs))
    ;; Partition facts into domain-slot values vs EXTENSION-FACT fallbacks
    (let* ((domain-names (make-domain-name-set specs))
           (entities (sort (alexandria:hash-table-values entities-by-qid) #'string< :key #'entity-qid))
           (slot-values (make-hash-table :test 'equal)) ; (qid . pred-slug) -> list of coerced values
           (candidate-facts (make-hash-table :test 'equal)) ; (qid . pred-slug) -> list of (fact . coerced-val)
           (extension-facts '())
           (next-rid 1000)
           (used-uids (make-hash-table :test 'equal))
           (ent-rids (make-hash-table :test 'equal))
           (ext-rids (make-hash-table :test 'equal))
           (entity-forms '())
           (data-forms '()))
      (dolist (f facts)
        (let* ((subj-qid (fact-subject f))
               (subj-ent (gethash subj-qid entities-by-qid))
               (etype (and subj-ent (entity-type-slug subj-ent)))
               (smap (and etype (gethash etype type-slot-map)))
               (sinfo (and smap (gethash (fact-predicate f) smap))))
          (if (and sinfo (fact-active-export-p f))
              (multiple-value-bind (ok val)
                  (domain-466-coerce-fact-value f (third sinfo) entities-by-qid cards-by-type encoding)
                (if ok
                    (push (cons f val) (gethash (cons subj-qid (fact-predicate f)) candidate-facts))
                    (push f extension-facts)))
              (push f extension-facts))))
      ;; Resolve single-valued conflicts into EXTENSION-FACT; commit clean values to slot-values
      (maphash
       (lambda (key pairs)
         (let* ((subj-qid (car key))
                (pred-slug (cdr key))
                (etype (entity-type-slug (gethash subj-qid entities-by-qid)))
                (sinfo (gethash pred-slug (gethash etype type-slot-map)))
                (multi-p (fourth sinfo))
                (ordered (nreverse pairs)))
           (cond
             (multi-p
              (setf (gethash key slot-values)
                    (remove-duplicates (mapcar #'cdr ordered) :test #'equal)))
             ((= 1 (length ordered))
              (setf (gethash key slot-values) (list (cdar ordered))))
             (t
              ;; Multiple values for a single-valued slot -> preserve all in EXTENSION-FACT
              (dolist (p ordered) (push (car p) extension-facts))))))
       candidate-facts)
      (setf extension-facts (sort extension-facts #'string< :key #'fact-id))
      (labels ((alloc-entity (domain key)
                 (let* ((rid next-rid)
                        (uid (statice-deterministic-uid (format nil "~A|~A|~A" schema-name domain key)
                                                        used-uids)))
                   (incf next-rid)
                   (push (format nil "(:ENTITY (~A ~D ~D ~D ~D NIL))"
                                 (statice-lisp-string domain encoding)
                                 rid (first uid) (second uid) (third uid))
                         entity-forms)
                   rid))
               (fv (val type-spec)
                 (statice-format-value val type-spec domain-names encoding))
               (emit-row (rel vals)
                 (push (format nil "(:RELATION-DATA ~A NIL (~{~A~^ ~}))"
                               (statice-lisp-string rel encoding) vals)
                       data-forms)))
        ;; Allocate entities in their concrete domain (or NH-ENTITY if untyped)
        (dolist (e entities)
          (let* ((etype (entity-type-slug e))
                 (domain (if (and etype (gethash etype cards-by-type))
                             (domain-466-type-name etype)
                             "NH-ENTITY")))
            (setf (gethash (entity-qid e) ent-rids)
                  (alloc-entity domain (entity-qid e)))))
        (dolist (f extension-facts)
          (setf (gethash (fact-id f) ext-rids)
                (alloc-entity "EXTENSION-FACT" (fact-id f))))
        ;; Metadata
        (emit-row "%%$sdinfo" (list (fv (list schema-name pkg-name) :symbol)))
        (emit-row "%%$areas" (list (fv '("NIL" "LISP") :symbol) (fv 1 :integer)))
        ;; Emit NH-ENTITY + ancestor/concrete domain tuples for every entity
        (dolist (e entities)
          (let* ((qid (entity-qid e))
                 (rid (gethash qid ent-rids))
                 (etype (entity-type-slug e)))
            (emit-row "NH-ENTITY"
                      (list (fv rid "NH-ENTITY")
                            (fv qid :string)
                            (fv (entity-slug e) :string)
                            (fv (entity-canonical-name e) :string)
                            (fv etype :string)
                            (fv (vocab-string (entity-meta-kind e)) :string)
                            (fv (entity-summary e) :string)
                            (fv (if (entity-stub-p e) t nil) :boolean)))
            (let ((seen (make-hash-table :test 'equal)))
              (dolist (al (entity-aliases e))
                (let ((norm-al (encode-export-string al encoding :strip-controls t)))
                  (unless (gethash norm-al seen)
                    (setf (gethash norm-al seen) t)
                    (emit-row "%$NH-ENTITY-ALIASES" (list (fv rid "NH-ENTITY") (fv norm-al :string)))))))
            (when (and etype (gethash etype cards-by-type))
              (dolist (anc-ts (domain-466-card-ancestors etype cards-by-type))
                (let* ((dname (domain-466-type-name anc-ts))
                       (own-slots (gethash anc-ts card-slots))
                       (row-vals (list (fv rid dname))))
                  (dolist (slot own-slots)
                    (destructuring-bind (pred-slug sname base-type multi-p uniq) slot
                      (declare (ignore uniq))
                      (let ((vals (gethash (cons qid pred-slug) slot-values)))
                        (if multi-p
                            (dolist (v vals)
                              (let ((encoded-v (if (stringp base-type)
                                                   (fv (gethash v ent-rids) base-type)
                                                   (fv v base-type))))
                                (emit-row (format nil "%$~A-~A" dname sname)
                                          (list (fv rid dname) encoded-v))))
                            (let ((single-v (cond
                                              (vals
                                               (let ((v (first vals)))
                                                 (if (stringp base-type) (gethash v ent-rids) v)))
                                              ((stringp base-type) 0)
                                              ((eq base-type :boolean) :null)
                                              (t nil))))
                              (push (fv single-v base-type) row-vals))))))
                  (emit-row dname (nreverse row-vals)))))))
        ;; Emit EXTENSION-FACT tuples
        (dolist (f extension-facts)
          (let* ((fid (fact-id f))
                 (rid (gethash fid ext-rids))
                 (odata (statice-decode-fact-object (fact-object f) encoding))
                 (obj-ent-qid (getf odata :entity-qid))
                 (obj-ent-rid (if obj-ent-qid (or (gethash obj-ent-qid ent-rids) 0) 0)))
            (emit-row "EXTENSION-FACT"
                      (list (fv rid "EXTENSION-FACT")
                            (fv fid :string)
                            (fv (gethash (fact-subject f) ent-rids) "NH-ENTITY")
                            (fv (fact-predicate f) :string)
                            (fv (getf odata :kind) :string)
                            (fv obj-ent-rid "NH-ENTITY")
                            (fv (getf odata :string) :string)
                            (fv (getf odata :integer) :integer)
                            (fv (getf odata :float) :single-float)
                            (fv (getf odata :boolean) :boolean)
                            (fv (if (getf odata :absent) t nil) :boolean)
                            (fv (vocab-string (fact-status f)) :string)
                            (fv (fact-source-ref f) :string)))))
        ;; Stream sections in exact Statice 466 dump order
        (emit-statice-schema-forms specs domain-names stream encoding)
        (dolist (form (nreverse entity-forms)) (write-line form stream))
        (dolist (form (nreverse data-forms)) (write-line form stream))))))

;;; Public entry point & write-snapshot method

(defun snapshot->statice (snapshot stream
                          &key (include-justifications t include-justifications-p)
                               status encoding subgraph (hops 0) (closed t)
                               since-revision dedup-anchors justifications
                               profile)
  "Serialize SNAPSHOT to STREAM as a Statice 466 logical dump (:reified-466 or :domain-466)."
  (let ((eff-profile (check-vocab 'statice-profile (or profile :reified-466) :field "profile")))
    (multiple-value-bind (prepared meta)
        (apply #'prepare-export-snapshot snapshot
               :status status :encoding encoding
               :subgraph subgraph :hops hops :closed closed
               :since-revision since-revision
               :dedup-anchors dedup-anchors :justifications justifications
               :default-status :all
               :default-encoding :ascii-lossy
               :default-dedup-anchors :batches
               :apply-lossy-transform nil
               (when include-justifications-p
                 (list :include-justifications include-justifications)))
      (ecase eff-profile
        (:reified-466 (write-statice-reified-466 prepared meta stream))
        (:domain-466 (write-statice-domain-466 prepared meta stream)))))
  snapshot)

(defmethod write-snapshot ((format (eql :statice)) snapshot stream
                           &key (include-justifications t include-justifications-p)
                                status encoding subgraph (hops 0) (closed t)
                                since-revision dedup-anchors justifications
                                profile mode tms)
  (declare (ignore mode tms))
  (apply #'snapshot->statice snapshot stream
         :status status :encoding encoding
         :subgraph subgraph :hops hops :closed closed
         :since-revision since-revision
         :dedup-anchors dedup-anchors :justifications justifications
         :profile profile
         (when include-justifications-p
           (list :include-justifications include-justifications))))

;;; Round-Trip Statice 466 (:reified-466) Logical Dump Parser -> CLUSTER-SNAPSHOT

(defun statice-reconstruct-object (obj-kind obj-ent-rid obj-str obj-int obj-bool obj-absent obj-dt ent-rid->qid)
  "Reconstruct a Cartulary OBJECT-REF from NH-FACT relation-data columns."
  (cond
    ((or (equal obj-kind "absent") (eq obj-absent t))
     (make-absent-object))
    ((equal obj-kind "entity")
     (let ((qid (gethash obj-ent-rid ent-rid->qid)))
       (unless qid
         (invalid "statice-dump" "NH-FACT references unknown object entity rid ~S." obj-ent-rid))
       (make-entity-object qid)))
    ((equal obj-kind "literal:integer")
     (make-literal-object obj-int :integer))
    ((equal obj-kind "literal:boolean")
     (make-literal-object (and obj-bool (not (eq obj-bool :statice-null)) t) :boolean))
    ((equal obj-kind "literal:decimal")
     (let ((num (if (stringp obj-str)
                    (multiple-value-bind (n ok) (sexp-parse-number obj-str)
                      (if ok n (invalid "statice-dump" "Invalid decimal literal ~S." obj-str)))
                    obj-int)))
       (make-literal-object num :decimal)))
    ((equal obj-kind "literal:string")
     (make-literal-object (or obj-str "") :string))
    ((equal obj-kind "literal:date")
     (make-literal-object (or obj-str "") :date))
    ((equal obj-kind "literal:json")
     (make-literal-object (if (stringp obj-str) (parse-json obj-str) obj-str) :json))
    (t
     (let ((dt (when (and (stringp obj-dt) (plusp (length obj-dt)))
                 (ignore-errors (parse-vocab 'literal-datatype obj-dt)))))
       (cond ((eq dt :integer) (make-literal-object obj-int :integer))
             ((eq dt :boolean) (make-literal-object (and obj-bool (not (eq obj-bool :statice-null)) t) :boolean))
             ((eq dt :json) (make-literal-object (if (stringp obj-str) (parse-json obj-str) obj-str) :json))
             (t (make-literal-object (or obj-str "") dt)))))))

(defun statice-dump->snapshot (source)
  "Parse a Cartulary Statice 466 (:reified-466) logical dump from string or stream SOURCE
back into a CLUSTER-SNAPSHOT."
  (let ((forms (read-sexp-forms source))
        (cluster-row nil)
        (cluster-imports '())
        (card-rows '())
        (card-rid->slug (make-hash-table :test 'eql))
        (card-expected (make-hash-table :test 'eql))
        (pdef-rows '())
        (anchor-rows '())
        (anchor-rid->id (make-hash-table :test 'eql))
        (batch-anchors (make-hash-table :test 'eql))
        (entity-rows '())
        (ent-rid->qid (make-hash-table :test 'eql))
        (ent-aliases (make-hash-table :test 'eql))
        (fact-rows '())
        (fact-rid->id (make-hash-table :test 'eql))
        (just-rows '())
        (just-ants (make-hash-table :test 'eql))
        (seen-entity-rids (make-hash-table :test 'eql)))
    (dolist (form forms)
      (when (consp form)
        (case (first form)
          (:entity
           (let ((spec (second form)))
             (when (and (consp spec) (integerp (second spec)))
               (setf (gethash (second spec) seen-entity-rids) (first spec)))))
          (:relation-data
           (let ((rel (second form))
                 (vals (fourth form)))
             (when (and (stringp rel) (listp vals))
               (cond
                 ((string= rel "NH-CLUSTER")
                  (setf cluster-row vals))
                 ((string= rel "%$NH-CLUSTER-IMPORTS")
                  (when (stringp (second vals)) (push (second vals) cluster-imports)))
                 ((string= rel "NH-SCHEMA-CARD")
                  (push vals card-rows)
                  (setf (gethash (first vals) card-rid->slug) (second vals)))
                 ((string= rel "%$NH-SCHEMA-CARD-EXPECTED-PREDICATES")
                  (push (second vals) (gethash (first vals) card-expected)))
                 ((string= rel "NH-PREDICATE-DEF")
                  (push vals pdef-rows))
                 ((string= rel "NH-SOURCE-ANCHOR")
                  (push vals anchor-rows)
                  (setf (gethash (first vals) anchor-rid->id) (second vals)))
                 ((string= rel "%$NH-ANCHOR-BATCH-ANCHORS")
                  (push (second vals) (gethash (first vals) batch-anchors)))
                 ((string= rel "NH-ENTITY")
                  (push vals entity-rows)
                  (setf (gethash (first vals) ent-rid->qid) (second vals)))
                 ((string= rel "%$NH-ENTITY-ALIASES")
                  (push (second vals) (gethash (first vals) ent-aliases)))
                 ((string= rel "NH-FACT")
                  (push vals fact-rows)
                  (setf (gethash (first vals) fact-rid->id) (second vals)))
                 ((string= rel "NH-JUSTIFICATION")
                  (push vals just-rows))
                 ((string= rel "%$NH-JUSTIFICATION-ANTECEDENTS")
                  (push (second vals) (gethash (first vals) just-ants))))))))))
    (unless cluster-row
      (invalid "statice-dump" "Statice dump does not contain an NH-CLUSTER relation-data row."))
    (destructuring-bind (crid cid prefix layer-str gate-str desc version last-commit parent-rev created-at)
        cluster-row
      (declare (ignore crid))
      (let* ((cluster (make-cluster-instance
                       :layer-kind (parse-vocab 'layer-kind (or layer-str "general") :field "layer_kind")
                       :id (check-cluster-id cid :field "cluster")
                       :prefix prefix
                       :gate-status (parse-vocab 'gate-status (or gate-str "draft") :field "gate_status")
                       :description desc
                       :version (if (integerp version) (max 1 version) 1)
                       :last-commit last-commit
                       :parent-revision-id parent-rev
                       :imported-cluster-ids (sort (remove-duplicates cluster-imports :test #'string=) #'string<)
                       :created-at created-at))
             (schema-cards
               (loop for row in (nreverse card-rows)
                     collect (destructuring-bind (rid type-slug crid2 mk-str parent-rid updated-at) row
                               (declare (ignore crid2))
                               (make-instance 'schema-card
                                              :cluster-id cid
                                              :type-slug type-slug
                                              :parent-type-slug (when (and (integerp parent-rid) (plusp parent-rid))
                                                                  (gethash parent-rid card-rid->slug))
                                              :meta-kind (parse-vocab 'meta-kind (or mk-str "general") :field "meta_kind")
                                              :expected-predicates (sort (remove-duplicates (copy-list (gethash rid card-expected))
                                                                                            :test #'string=)
                                                                         #'string<)
                                              :updated-at updated-at))))
             (predicate-defs
               (loop for row in (nreverse pdef-rows)
                     when (eq (fourth row) t) ; declared-p = T
                     collect (destructuring-bind (rid slug crid2 declared-p vk-str card-str pdesc inv-slug) row
                               (declare (ignore rid crid2 declared-p))
                               (make-instance 'predicate-def
                                              :cluster-id cid
                                              :slug slug
                                              :value-kind (parse-vocab 'value-kind (or vk-str "entity") :field "value_kind")
                                              :cardinality (parse-vocab 'cardinality (or card-str "multi") :field "cardinality")
                                              :description pdesc
                                              :inverse-slug inv-slug))))
             (anchors
               (loop for row in (nreverse anchor-rows)
                     collect (destructuring-bind (rid aid akey crid2 kind-str loc title cov-str rat) row
                               (declare (ignore rid crid2))
                               (make-instance 'source-anchor
                                              :id aid
                                              :cluster-id cid
                                              :anchor-key akey
                                              :kind (parse-vocab 'anchor-kind kind-str :field "kind")
                                              :locator loc
                                              :title title
                                              :coverage-status (parse-vocab 'coverage-status (or cov-str "uncataloged")
                                                                            :field "coverage_status")
                                              :scope-rationale rat))))
             (entities
               (loop for row in (nreverse entity-rows)
                     for qid = (second row)
                     ;; Only include own-cluster entities in snapshot-entities; external stubs stay in ent-rid->qid
                     when (and (valid-qid-p qid) (string= (qid-cluster-id qid) cid))
                     collect (destructuring-bind (rid eqid eslug crid2 cname etype card-rid mk-str summary is-stub cat cby) row
                               (declare (ignore eqid crid2 card-rid))
                               (make-entity :cluster-id cid
                                            :slug eslug
                                            :canonical-name cname
                                            :aliases (sort (remove-duplicates (copy-list (gethash rid ent-aliases)) :test #'string=)
                                                           #'string<)
                                            :summary summary
                                            :type-slug etype
                                            :meta-kind (parse-vocab 'meta-kind (or mk-str "general") :field "meta_kind")
                                            :stub-p (eq is-stub t)
                                            :created-by cby
                                            :created-at cat))))
             (explicit-just-ids (make-hash-table :test 'equal))
             (justifications '())
             (facts '()))
        ;; Parse explicit NH-JUSTIFICATION rows first
        (dolist (row (nreverse just-rows))
          (destructuring-bind (rid jid frid sup-str rname detail-str cat) row
            (let ((fid (gethash frid fact-rid->id)))
              (when fid
                (setf (gethash jid explicit-just-ids) t)
                (let ((ants (sort (remove nil (mapcar (lambda (arid) (gethash arid fact-rid->id))
                                                      (gethash rid just-ants)))
                                  #'string<)))
                  (push (make-instance 'justification
                                       :id jid
                                       :fact-id fid
                                       :support (parse-vocab 'support-type sup-str :field "support")
                                       :rule-name rname
                                       :antecedents ants
                                       :detail (when (and (stringp detail-str) (plusp (length detail-str)))
                                                 (parse-json detail-str))
                                       :created-at cat)
                        justifications))))))
        ;; Parse NH-FACT rows and reconstruct any inlined justifications
        (dolist (row (nreverse fact-rows))
          (destructuring-bind (rid fid crid2 subj-rid pred pdef-rid obj-kind obj-ent-rid
                               obj-str obj-int obj-bool obj-absent obj-dt obj-disp
                               status-str conf sref aby cat rat rcause batch-rid inl-jid inl-jsup)
              row
            (declare (ignore rid crid2 pdef-rid obj-disp))
            (let* ((subj-qid (or (gethash subj-rid ent-rid->qid)
                                 (invalid "statice-dump" "NH-FACT ~A references unknown subject rid ~S." fid subj-rid)))
                   (obj (statice-reconstruct-object obj-kind obj-ent-rid obj-str obj-int obj-bool obj-absent obj-dt ent-rid->qid))
                   (aids (when (and (integerp batch-rid) (plusp batch-rid))
                           (sort (remove nil (mapcar (lambda (arid) (gethash arid anchor-rid->id))
                                                     (gethash batch-rid batch-anchors)))
                                 #'string<)))
                   (eff-conf (if (realp conf) (min 1 (max 0 (if (= conf (round conf)) (round conf) conf))) 1)))
              (push (make-instance 'fact
                                   :id fid
                                   :cluster-id cid
                                   :subject subj-qid
                                   :predicate pred
                                   :object obj
                                   :status (parse-vocab 'fact-status (or status-str "active") :field "status")
                                   :asserted-by aby
                                   :source-ref sref
                                   :anchor-ids aids
                                   :confidence eff-conf
                                   :created-at cat
                                   :retracted-at rat
                                   :retraction-cause rcause)
                    facts)
              (when (and (stringp inl-jid) (not (gethash inl-jid explicit-just-ids)))
                (setf (gethash inl-jid explicit-just-ids) t)
                (push (make-instance 'justification
                                     :id inl-jid
                                     :fact-id fid
                                     :support (parse-vocab 'support-type (or inl-jsup "source") :field "support")
                                     :detail (let ((d (json-object)))
                                               (when sref (setf (gethash "source_ref" d) sref))
                                               (when aby (setf (gethash "asserted_by" d) aby))
                                               (when aids (setf (gethash "anchor_ids" d) (coerce aids 'vector)))
                                               d)
                                     :created-at cat)
                      justifications)))))
        (make-cluster-snapshot :cluster cluster
                               :entities entities
                               :facts (nreverse facts)
                               :justifications (nreverse justifications)
                               :schema-cards schema-cards
                               :predicate-defs predicate-defs
                               :anchors anchors)))))
