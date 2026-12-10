(in-package #:cartulary.core)

;;; Records carry a declared wire shape: each field has a wire key and a kind.
;;; Scalar kinds: :string :timestamp :cluster-id :slug :qid :uuid :integer :number
;;; :unit-interval :boolean :json :object-ref (:keyword <vocabulary>).
;;; Compound kinds: (:list <scalar-kind>) and :weights (cluster-id → number or NIL).

(defclass record () ()
  (:documentation "Mixin for persisted records whose wire shape is declared by DEFINE-RECORD."))

(defstruct (field (:copier nil))
  (slot nil :type symbol)
  (accessor nil :type symbol)
  (wire-key "" :type string)
  (kind nil)
  (required nil :type boolean))

(defstruct (record-spec (:copier nil))
  (name nil :type symbol)
  (wire-name "" :type string)
  (key-slots '() :type list)
  (fields '() :type list)
  (sorted-fields '() :type list))

(defvar *record-specs* (make-hash-table :test 'eq))
(defvar *record-specs-by-wire-name* (make-hash-table :test 'equal))

(defun register-record-spec (class-name wire-name key-slots fields)
  (let ((spec (make-record-spec :name class-name :wire-name wire-name
                                :key-slots key-slots :fields fields
                                :sorted-fields (sort (copy-list fields) #'string< :key #'field-wire-key))))
    (setf (gethash class-name *record-specs*) spec
          (gethash wire-name *record-specs-by-wire-name*) spec)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun kebab->snake (name)
    (substitute #\_ #\- (string-downcase (string name)))))

(defmacro define-record (name (&rest superclasses) (&key wire-name key documentation) &body field-forms)
  (flet ((parse (form)
           (destructuring-bind (slot kind &key (initform nil) wire-key required accessor) form
             (list slot kind initform wire-key required
                   (or accessor (alexandria:symbolicate name '#:- slot))))))
    (let ((fields (mapcar #'parse field-forms)))
      `(progn
         (defclass ,name (,@superclasses record)
           ,(loop for (slot nil initform nil nil accessor) in fields
                  collect `(,slot :initarg ,(alexandria:make-keyword slot)
                                  :initform ,initform
                                  :accessor ,accessor))
           ,@(when documentation `((:documentation ,documentation))))
         (register-record-spec
          ',name ,wire-name ',key
          (list ,@(loop for (slot kind nil wire-key required accessor) in fields
                        collect `(make-field :slot ',slot :accessor ',accessor
                                             :wire-key ,(or wire-key (kebab->snake slot))
                                             :kind ',kind :required ,required))))
         ',name))))

(defun record-spec-named (class-name)
  (or (gethash class-name *record-specs*)
      (error "~S is not a Cartulary record class." class-name)))

(defun record-spec-for (record)
  (loop for class in (sb-mop:class-precedence-list (class-of record))
        for spec = (gethash (class-name class) *record-specs*)
        when spec return spec
        finally (error "~S is not a Cartulary record." record)))

(defun record-spec-by-wire-name (wire-name)
  (or (gethash wire-name *record-specs-by-wire-name*)
      (invalid "record" "~S is not a record type." wire-name)))

(defun record-wire-name (record)
  (record-spec-wire-name (record-spec-for record)))

(defun record-sort-key (record)
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (slot) (or (slot-value record slot) ""))
                  (record-spec-key-slots (record-spec-for record)))))

(defun copy-field-value (value)
  "Deep copy of any record field value: strings, conses, JSON objects and arrays."
  (typecase value
    (string (copy-seq value))
    (cons (cons (copy-field-value (car value)) (copy-field-value (cdr value))))
    (hash-table (let ((copy (make-hash-table :test (hash-table-test value)
                                             :size (max 1 (hash-table-count value)))))
                  (maphash (lambda (key item)
                             (setf (gethash (copy-field-value key) copy) (copy-field-value item)))
                           value)
                  copy))
    (vector (map 'vector #'copy-field-value value))
    (t value)))

(defun copy-record (record)
  "Independent copy of RECORD: same class, deep-copied declared field values."
  (let ((copy (allocate-instance (class-of record))))
    (dolist (field (record-spec-fields (record-spec-for record)) copy)
      (let ((slot (field-slot field)))
        (setf (slot-value copy slot) (copy-field-value (slot-value record slot)))))))

(defun copy-record-with (record &rest slot-overrides)
  "Independent copy of RECORD with SLOT-OVERRIDES applied.
Keys may be keywords (e.g. :status) or slot symbols matching declared field slots."
  (let ((copy (copy-record record))
        (fields (record-spec-fields (record-spec-for record))))
    (loop for (key value) on slot-overrides by #'cddr
          for field = (find (symbol-name key) fields
                            :key (lambda (f) (symbol-name (field-slot f)))
                            :test #'string=)
          do (unless field
               (error "~S is not a declared slot of ~S." key (class-name (class-of record))))
             (setf (slot-value copy (field-slot field)) (copy-field-value value)))
    copy))

;;; Object refs: (:entity qid) | (:literal json-value datatype-or-nil) | (:absent)

(defun literal-value-matches-datatype-p (value datatype)
  "True when literal VALUE conforms to explicit literal DATATYPE."
  (ecase datatype
    (:integer (integerp value))
    (:decimal (realp value))
    (:boolean (or (eq value t) (null value)))
    (:string (stringp value))
    (:date (stringp value))
    (:json t)))

(defun make-entity-object (qid)
  (list :entity (check-qid qid :field "object.entity")))

(defun make-literal-object (value &optional datatype)
  (when datatype
    (check-vocab 'literal-datatype datatype :field "object.datatype")
    (unless (literal-value-matches-datatype-p value datatype)
      (invalid "object" "Literal ~S does not match datatype ~A." value (vocab-string datatype))))
  (list :literal value datatype))

(defun make-absent-object ()
  (list :absent))

(defun entity-object-p (object) (and (consp object) (eq (first object) :entity)))
(defun literal-object-p (object) (and (consp object) (eq (first object) :literal)))
(defun absent-object-p (object) (and (consp object) (eq (first object) :absent)))
(defun object-qid (object) (and (entity-object-p object) (second object)))
(defun object-literal-value (object) (and (literal-object-p object) (second object)))
(defun object-literal-datatype (object) (and (literal-object-p object) (third object)))

(defun object-ref-p (object)
  (or (and (entity-object-p object) (= (length object) 2) (valid-qid-p (second object)))
      (and (literal-object-p object) (= (length object) 3)
           (or (null (third object))
               (and (vocab-member-p 'literal-datatype (third object))
                    (literal-value-matches-datatype-p (second object) (third object)))))
      (and (absent-object-p object) (= (length object) 1))))

;;; Field validation, run on every record construction

(defun weights-p (value)
  (and (listp value)
       (every (lambda (pair)
                (and (consp pair) (valid-cluster-id-p (car pair))
                     (or (null (cdr pair)) (realp (cdr pair)))))
              value)))

(defun scalar-kind-valid-p (kind value)
  (if (consp kind)
      (ecase (first kind)
        (:keyword (vocab-member-p (second kind) value)))
      (ecase kind
        ((:string :timestamp) (stringp value))
        (:cluster-id (valid-cluster-id-p value))
        (:slug (valid-slug-p value))
        (:qid (valid-qid-p value))
        (:uuid (valid-uuid-p value))
        (:integer (integerp value))
        (:number (realp value))
        (:unit-interval (and (realp value) (<= 0 value 1)))
        (:boolean (or (eq value t) (null value)))
        (:json t)
        (:object-ref (object-ref-p value)))))

(defun list-kind-p (kind) (and (consp kind) (eq (first kind) :list)))

(defun field-value-valid-p (kind value)
  (cond ((list-kind-p kind)
         (and (listp value) (every (lambda (item) (scalar-kind-valid-p (second kind) item)) value)))
        ((eq kind :weights) (weights-p value))
        ((eq kind :boolean) (or (eq value t) (null value)))
        ((null value) t)
        (t (scalar-kind-valid-p kind value))))

(defun validate-record (record)
  (let ((spec (record-spec-for record)))
    (dolist (field (record-spec-fields spec) record)
      (let ((value (slot-value record (field-slot field)))
            (kind (field-kind field)))
        (when (and (field-required field) (null value))
          (invalid (field-wire-key field) "~A requires ~A."
                   (record-spec-wire-name spec) (field-wire-key field)))
        (unless (field-value-valid-p kind value)
          (invalid (field-wire-key field) "~S is not a valid ~(~A~) for ~A."
                   value kind (record-spec-wire-name spec)))))))

(defmethod initialize-instance :after ((record record) &key)
  (validate-record record))

;;; Clusters

(define-record cluster () (:wire-name "cluster" :key (id))
  (id :cluster-id :required t)
  (description :string)
  (prefix :string)
  (gate-status (:keyword gate-status) :initform :draft :required t)
  (version :integer :initform 0 :required t)
  (parent-revision-id :cluster-id :wire-key "parent_revision")
  (imported-cluster-ids (:list :cluster-id) :wire-key "imports")
  (last-commit :uuid)
  (created-at :timestamp))

(defclass general-cluster (cluster) ())
(defclass source-catalog-cluster (cluster) ())
(defclass synthesis-cluster (cluster) ())
(defclass app-design-cluster (cluster) ())

(defgeneric cluster-layer-kind (cluster)
  (:method ((cluster general-cluster)) :general)
  (:method ((cluster source-catalog-cluster)) :source-catalog)
  (:method ((cluster synthesis-cluster)) :synthesis)
  (:method ((cluster app-design-cluster)) :app-design))

(defun layer-kind-cluster-class (layer-kind)
  (ecase (check-vocab 'layer-kind layer-kind :field "layer_kind")
    (:general 'general-cluster)
    (:source-catalog 'source-catalog-cluster)
    (:synthesis 'synthesis-cluster)
    (:app-design 'app-design-cluster)))

(defun make-cluster-instance (&rest initargs &key layer-kind &allow-other-keys)
  "Construct the cluster subclass that dispatches the Layer 1/2/3 guards for LAYER-KIND."
  (apply #'make-instance (layer-kind-cluster-class layer-kind)
         (alexandria:remove-from-plist initargs :layer-kind)))

;;; Ontology records

(define-record entity () (:wire-name "entity" :key (qid))
  (qid :qid :required t)
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (slug :slug :required t)
  (canonical-name :string)
  (aliases (:list :string))
  (summary :string)
  (type-slug :slug :wire-key "type")
  (meta-kind (:keyword meta-kind) :initform :general :required t)
  (stub-p :boolean :wire-key "is_stub")
  (tombstoned-p :boolean :initform nil :wire-key "tombstoned")
  (created-by :string)
  (created-at :timestamp))

(defmethod initialize-instance :before ((entity entity) &key qid cluster-id slug)
  (when (and qid cluster-id slug (string/= qid (make-qid cluster-id slug)))
    (invalid "qid" "~S does not equal ~A#~A." qid cluster-id slug)))

(defun make-entity (&rest initargs &key cluster-id slug &allow-other-keys)
  "Construct an entity, deriving its QID from CLUSTER-ID and SLUG."
  (apply #'make-instance 'entity :qid (make-qid cluster-id slug) initargs))

(define-record fact () (:wire-name "fact" :key (id))
  (id :uuid :required t)
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (subject :qid :required t)
  (predicate :slug :required t)
  (object :object-ref :required t)
  (status (:keyword fact-status) :initform :active :required t)
  (asserted-by :string)
  (source-ref :string)
  (anchor-ids (:list :uuid))
  (confidence :unit-interval :initform 1 :required t)
  (created-at :timestamp)
  (retracted-at :timestamp)
  (retraction-cause :uuid))

(defun fact-live-p (fact)
  "True when FACT's status is one of +LIVE-FACT-STATUSES+ (:active, :disputed, :human-verified)."
  (and (member (fact-status fact) +live-fact-statuses+) t))

(define-record justification () (:wire-name "justification" :key (id))
  (id :uuid :required t)
  (fact-id :uuid :required t)
  (support (:keyword support-type) :required t)
  (rule-name :string)
  (antecedents (:list :string))
  (out-antecedents (:list :string) :wire-key "out_antecedents")
  (detail :json)
  (created-at :timestamp))

(defun justification-disabled-p (justification)
  "True when JUSTIFICATION has been selectively disabled via its detail object."
  (let ((detail (justification-detail justification)))
    (and (hash-table-p detail) (eq t (gethash "disabled" detail)))))

(define-record schema-card () (:wire-name "schema-card" :key (cluster-id type-slug))
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (type-slug :slug :wire-key "type" :required t)
  (parent-type-slug :slug :wire-key "parent_type")
  (parent-type-slugs (:list :slug) :initform nil :wire-key "parent_types")
  (meta-kind (:keyword meta-kind) :initform :general :required t)
  (expected-predicates (:list :slug))
  (updated-at :timestamp))

(defun schema-card-parents (card)
  "All direct parent type slugs of CARD, merging singular parent_type and parent_types."
  (when card
    (let ((single (schema-card-parent-type-slug card))
          (multi (schema-card-parent-type-slugs card)))
      (remove-duplicates (if single (cons single multi) (copy-list multi))
                         :test #'string= :from-end t))))

(define-record predicate-def () (:wire-name "predicate-def" :key (cluster-id slug))
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (slug :slug :required t)
  (cardinality (:keyword cardinality) :initform :multi :required t)
  (value-kind (:keyword value-kind) :initform :entity :required t)
  (inverse-slug :slug :wire-key "inverse")
  (description :string)
  (literal-datatype (:keyword literal-datatype) :wire-key "literal_datatype")
  (domain-types (:list :slug) :wire-key "domain_types")
  (range-types (:list :slug) :wire-key "range_types")
  (allowed-values (:list :string) :wire-key "allowed_values")
  (unique-p :boolean :wire-key "unique")
  (read-only-p :boolean :wire-key "read_only")
  (default-value :json :wire-key "default_value"))

(define-record rule () (:wire-name "rule" :key (cluster-id name))
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (name :slug :required t)
  (direction (:keyword rule-direction) :initform :backward :required t)
  (importance :number :initform 0 :required t)
  (body :json :required t)
  (head :json :required t)
  (enabled-p :boolean :initform t :wire-key "enabled")
  (description :string)
  (created-by :string)
  (created-at :timestamp))

;;; Layer 1 records

(define-record source-anchor () (:wire-name "source-anchor" :key (cluster-id anchor-key))
  (id :uuid :required t)
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (anchor-key :string :required t)
  (kind (:keyword anchor-kind) :required t)
  (locator :string :required t)
  (title :string)
  (coverage-status (:keyword coverage-status) :initform :uncataloged :required t)
  (scope-rationale :string))

(define-record competency-question () (:wire-name "competency-question" :key (cq-code))
  (id :uuid :required t)
  (domain-pack :string :required t)
  (cq-code :string :required t)
  (question-text :string :required t)
  (required-meta-kinds (:list (:keyword meta-kind))))

(defclass competency-pack ()
  ((name :initarg :name :reader competency-pack-name)
   (questions :initarg :questions :initform '() :reader competency-pack-questions))
  (:documentation "A named, global set of competency questions attached to clusters by name."))

(define-record cq-resolution () (:wire-name "cq-resolution" :key (cluster-id cq-code))
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (cq-code :string :required t)
  (status (:keyword cq-status) :initform :unanswered :required t)
  (supporting-fact-ids (:list :uuid))
  (rationale :string)
  (source-anchor-keys (:list :string))
  (updated-at :timestamp))

;;; Layer 2 records

(define-record alignment () (:wire-name "alignment" :key (id))
  (id :uuid :required t)
  (synth-cluster-id :cluster-id :wire-key "synth_cluster" :required t)
  (left-qid :qid :wire-key "left" :required t)
  (right-qid :qid :wire-key "right" :required t)
  (alignment-rel (:keyword alignment-rel) :required t)
  (distinguishing-invariant-qids (:list :qid) :wire-key "distinguishing_invariants")
  (notes :string)
  (asserted-by :string)
  (created-at :timestamp))

(define-record synthesis-profile () (:wire-name "synthesis-profile" :key (id))
  (id :uuid :required t)
  (synth-cluster-id :cluster-id :wire-key "synth_cluster" :required t)
  (profile-name :string :wire-key "name" :required t)
  (source-weights :weights)
  (design-axes :json)
  (active-p :boolean :wire-key "active" :initform t)
  (created-at :timestamp))

(define-record derivation () (:wire-name "derivation" :key (id))
  (id :uuid :required t)
  (lineage-id :uuid :required t)
  (synth-cluster-id :cluster-id :wire-key "synth_cluster" :required t)
  (profile-id :uuid :required t)
  (operator (:keyword derivation-operator) :required t)
  (source-qids (:list :qid) :wire-key "source_entities")
  (target-qids (:list :qid) :wire-key "target_entities")
  (dropped-invariant-qids (:list :qid) :wire-key "dropped_invariants")
  (added-invariant-qids (:list :qid) :wire-key "added_invariants")
  (by-qids (:list :qid) :wire-key "by")
  (connects-qids (:list :qid) :wire-key "connects")
  (until :string)
  (drop-reason (:keyword drop-reason) :wire-key "reason")
  (rationale :string :required t)
  (jtms-fact-id :uuid)
  (supersedes-id :uuid :wire-key "supersedes")
  (status (:keyword derivation-status) :initform :active :required t)
  (created-by :string)
  (created-at :timestamp))

;;; Review feed

(define-record event () (:wire-name "event" :key (id))
  (id :uuid :required t)
  (cluster-id :cluster-id :wire-key "cluster" :required t)
  (kind (:keyword event-kind) :required t)
  (actor :string)
  (payload :json)
  (created-at :timestamp))

(defun record-cluster-id (record)
  "Owning cluster of RECORD, or NIL for records resolved through another record (justifications, competency-questions)."
  (typecase record
    (cluster (cluster-id record))
    (entity (entity-cluster-id record))
    (fact (fact-cluster-id record))
    (source-anchor (source-anchor-cluster-id record))
    (alignment (alignment-synth-cluster-id record))
    (synthesis-profile (synthesis-profile-synth-cluster-id record))
    (derivation (derivation-synth-cluster-id record))
    (event (event-cluster-id record))
    (schema-card (schema-card-cluster-id record))
    (predicate-def (predicate-def-cluster-id record))
    (cq-resolution (cq-resolution-cluster-id record))
    (rule (rule-cluster-id record))
    (t nil)))

(defun check-record-cluster (record cluster-id)
  "Validate that RECORD (when cluster-owned) belongs to CLUSTER-ID."
  (let ((owner (record-cluster-id record)))
    (when (and owner (string/= owner cluster-id))
      (invalid "cluster" "~A belongs to ~A, not ~A."
               (record-wire-name record) owner cluster-id)))
  record)
