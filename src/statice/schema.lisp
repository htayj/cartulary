(in-package #:cartulary.statice)

;;; Base CLOS handle class for all persistent Statice entity handles.

(defclass statice-handle ()
  ((database :initarg :database :reader handle-database)
   (qid :initarg :qid :reader entity-qid)
   (type-name :initarg :type-name :reader entity-type-of)
   (deleted-p :initform nil :accessor handle-deleted-p))
  (:documentation "CLOS handle representing a persistent entity in a Statice database."))

(defmethod print-object ((h statice-handle) stream)
  (print-unreadable-object (h stream :type t :identity nil)
    (format stream "~A~:[~; (deleted)~]" (entity-qid h) (handle-deleted-p h))))

;;; Template registries

(defvar *template-schemas* (make-hash-table :test 'eq))
(defvar *template-entity-types* (make-hash-table :test 'eq))
(defvar *template-entity-types-by-slug* (make-hash-table :test 'equal))
(defvar *accessor-registry* (make-hash-table :test 'eq))
(defvar *inverse-registry* (make-hash-table :test 'eq))
(defvar *schema-table-version* 0)

(defstruct (template-schema (:copier nil))
  (name nil :type symbol)
  (type-names '() :type list)
  (version 0 :type integer))

(defstruct (template-entity-type (:copier nil))
  (name nil :type symbol)
  (slug "" :type string)
  (parent-names '() :type list)
  (attributes '() :type list)
  (prefix "" :type string)
  (constructor nil)
  (multiple-indexes '() :type list)
  (documentation nil)
  (version 0 :type integer))

(defstruct (template-attribute (:copier nil))
  (name nil :type symbol)
  (slug "" :type string)
  (owner-type nil :type symbol)
  (accessor nil :type symbol)
  (raw-type-spec nil)
  (value-type nil)          ; :integer | :decimal | :boolean | :string | :symbol | entity-type-symbol
  (set-p nil :type boolean)
  (unique-p nil :type boolean)
  (initform nil)
  (initform-p nil :type boolean)
  (initfunction nil)
  (inverse nil)             ; symbol or nil
  (inverse-slug nil)        ; string or nil
  (read-only-p nil :type boolean)
  (no-nulls-p nil :type boolean)
  (index-p nil :type boolean)
  (inverse-index-p nil :type boolean)
  (inverse-index-exact-p nil :type boolean)
  (cached-p nil :type boolean)
  (documentation nil))

;;; Inspection generics (Statice 466 naming)

(defgeneric schema-name (schema)
  (:method ((s template-schema)) (template-schema-name s)))

(defgeneric schema-types (schema)
  (:method ((s template-schema))
    (mapcar #'get-template-entity-type (template-schema-type-names s))))

(defgeneric type-name (entity-type)
  (:method ((et template-entity-type)) (template-entity-type-name et)))

(defgeneric type-parent-names (entity-type &optional just-entities)
  (:method ((et template-entity-type) &optional just-entities)
    (let ((parents (template-entity-type-parent-names et)))
      (if just-entities
          (remove-if-not (lambda (p) (gethash p *template-entity-types*)) parents)
          parents))))

(defgeneric type-attributes (entity-type)
  (:method ((et template-entity-type)) (template-entity-type-attributes et)))

(defgeneric attribute-name (attr)
  (:method ((a template-attribute)) (template-attribute-name a)))

(defgeneric attribute-function-name (attr)
  (:method ((a template-attribute)) (template-attribute-accessor a)))

(defgeneric attribute-value-type (attr)
  (:method ((a template-attribute)) (template-attribute-value-type a)))

(defgeneric attribute-value-is-set (attr)
  (:method ((a template-attribute)) (template-attribute-set-p a)))

(defgeneric attribute-unique (attr)
  (:method ((a template-attribute)) (template-attribute-unique-p a)))

(defgeneric attribute-read-only (attr)
  (:method ((a template-attribute)) (template-attribute-read-only-p a)))

(defgeneric attribute-no-nulls (attr)
  (:method ((a template-attribute)) (template-attribute-no-nulls-p a)))

(defgeneric attribute-inverse-function-name (attr)
  (:method ((a template-attribute)) (template-attribute-inverse a)))

(defun get-template-schema (schema-name)
  (or (gethash schema-name *template-schemas*)
      (error 'schema-not-loaded
             :schema-name schema-name
             :message (format nil "Statice template schema ~S is not loaded." schema-name))))

(defun get-template-entity-type (type-name)
  (or (gethash type-name *template-entity-types*)
      (error 'statice-error
             :message (format nil "Statice template entity type ~S is not defined." type-name))))

;;; Slug & type-spec helpers

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun symbol->slug (sym)
    (let ((s (core:slugify (string sym))))
      (if (core:valid-slug-p s) s (error "Cannot derive Cartulary slug from ~S." sym))))

  (defun primitive-type-keyword (sym)
    (when (symbolp sym)
      (let ((name (string-upcase (symbol-name sym))))
        (cond ((member name '("INTEGER" "FIXNUM" "BIGNUM" "SIGNED-BYTE" "UNSIGNED-BYTE") :test #'string=)
               :integer)
              ((member name '("SINGLE-FLOAT" "DOUBLE-FLOAT" "SHORT-FLOAT" "LONG-FLOAT"
                              "FLOAT" "REAL" "NUMBER" "RATIONAL" "DECIMAL") :test #'string=)
               :decimal)
              ((member name '("BOOLEAN" "BOOL") :test #'string=)
               :boolean)
              ((member name '("STRING" "SIMPLE-STRING" "BASE-STRING" "TEXT") :test #'string=)
               :string)
              ((member name '("SYMBOL" "KEYWORD") :test #'string=)
               :symbol)
              (t nil)))))

  (defun parse-statice-type-spec (type-spec)
    "Parse a Statice attribute type spec -> (values normalized-value-type set-p).
Normalized-value-type is one of :integer :decimal :boolean :string :symbol, or an entity-type symbol."
    (cond
      ((and (consp type-spec)
            (symbolp (first type-spec))
            (string-equal (symbol-name (first type-spec)) "SET-OF"))
       (unless (= 2 (length type-spec))
         (error "Invalid SET-OF type specification ~S." type-spec))
       (multiple-value-bind (elem-type elem-set-p) (parse-statice-type-spec (second type-spec))
         (when elem-set-p
           (error "Nested SET-OF is not permitted in ~S." type-spec))
         (values elem-type t)))
      ((and (consp type-spec)
            (symbolp (first type-spec))
            (string-equal (symbol-name (first type-spec)) "INTEGER"))
       (values :integer nil))
      ((and (consp type-spec)
            (symbolp (first type-spec))
            (member (string-upcase (symbol-name (first type-spec)))
                    '("FLOAT" "SINGLE-FLOAT" "DOUBLE-FLOAT" "REAL") :test #'string=))
       (values :decimal nil))
      ((symbolp type-spec)
       (values (or (primitive-type-keyword type-spec) type-spec) nil))
      (t (error "Unsupported Statice attribute type specification ~S." type-spec))))

  (defun entity-value-type-p (val-type)
    (and (symbolp val-type) (not (keywordp val-type))))

  (defun validate-attribute-clause (clause type-name prefix pkg)
    (unless (and (consp clause) (>= (length clause) 2))
      (error "Malformed Statice attribute clause ~S on ~S." clause type-name))
    (destructuring-bind (slot-name type-spec &rest plist) clause
      (when (or (null slot-name) (not (symbolp slot-name)) (keywordp slot-name))
        (error "Invalid Statice attribute name ~S on ~S." slot-name type-name))
      (unless (evenp (length plist))
        (error "Odd-length options in Statice attribute clause ~S on ~S." clause type-name))
      (let ((allowed '(:unique :initform :inverse :inverse-exact :index :index-average-size
                       :cached :suppress-attribute-changed :inverse-index
                       :inverse-index-average-size :inverse-index-exact :inverse-cached
                       :cluster :area :attribute-set :function-set :read-only :foreign
                       :no-nulls :accessor :reader :writer :documentation)))
        (loop for (k nil) on plist by #'cddr
              unless (member k allowed)
                do (error "Unknown Statice attribute option ~S in ~S on ~S." k clause type-name)))
      (when (and (getf plist :accessor) (or (getf plist :reader) (getf plist :writer)))
        (error "Cannot specify both :ACCESSOR and :READER/:WRITER in ~S." clause))
      (multiple-value-bind (val-type set-p) (parse-statice-type-spec type-spec)
        (when (and set-p (getf plist :no-nulls))
          (error ":NO-NULLS is not allowed on set-valued attribute ~S on ~S." slot-name type-name))
        (let* ((default-accessor (intern (concatenate 'string prefix (symbol-name slot-name)) pkg))
               (accessor (or (getf plist :accessor) (getf plist :reader) default-accessor))
               (initform-p (not (null (get-properties plist '(:initform)))))
               (initform (getf plist :initform))
               (inverse (getf plist :inverse))
               (pred-slug (symbol->slug accessor))
               (inv-slug (when inverse (symbol->slug inverse))))
          (list :name slot-name
                :slug pred-slug
                :owner-type type-name
                :accessor accessor
                :raw-type-spec type-spec
                :value-type val-type
                :set-p set-p
                :unique-p (and (getf plist :unique) t)
                :initform initform
                :initform-p initform-p
                :inverse inverse
                :inverse-slug inv-slug
                :read-only-p (and (getf plist :read-only) t)
                :no-nulls-p (and (getf plist :no-nulls) t)
                :index-p (and (getf plist :index) t)
                :inverse-index-p (and (getf plist :inverse-index) t)
                :inverse-index-exact-p (and (getf plist :inverse-index-exact) t)
                :cached-p (and (getf plist :cached) t)
                :documentation (getf plist :documentation)))))))

;;; Inheritance & attribute resolution

(defun entity-type-ancestors (type-name)
  "Ordered list of entity-type symbols from TYPE-NAME up through parents (cycle-safe)."
  (let ((seen (make-hash-table :test 'eq))
        (out '()))
    (labels ((walk (tn)
               (unless (gethash tn seen)
                 (setf (gethash tn seen) t)
                 (push tn out)
                 (let ((et (gethash tn *template-entity-types*)))
                   (when et
                     (dolist (p (template-entity-type-parent-names et))
                       (walk p)))))))
      (walk type-name)
      (nreverse out))))

(defun entity-type-subtype-p (sub-type super-type)
  (or (eq sub-type super-type)
      (not (null (member super-type (entity-type-ancestors sub-type) :test #'eq)))))

(defun all-type-attributes (type-name)
  "All template-attributes applicable to TYPE-NAME (own + inherited, own overrides parent)."
  (let ((seen-slots (make-hash-table :test 'eq))
        (attrs '()))
    (dolist (tn (entity-type-ancestors type-name) (nreverse attrs))
      (let ((et (gethash tn *template-entity-types*)))
        (when et
          (dolist (a (template-entity-type-attributes et))
            (unless (gethash (template-attribute-name a) seen-slots)
              (setf (gethash (template-attribute-name a) seen-slots) t)
              (push a attrs))))))))

(defun resolve-attribute (type-name attr-designator &key (errorp t))
  "Resolve ATTR-DESIGNATOR (accessor symbol, slot symbol, keyword, or template-attribute) for TYPE-NAME."
  (cond
    ((template-attribute-p attr-designator) attr-designator)
    ((symbolp attr-designator)
     (or (gethash attr-designator *accessor-registry*)
         (when type-name
           (let ((target-name (symbol-name attr-designator)))
             (find-if (lambda (a)
                        (or (eq (template-attribute-accessor a) attr-designator)
                            (eq (template-attribute-name a) attr-designator)
                            (string-equal (symbol-name (template-attribute-name a)) target-name)
                            (string-equal (symbol-name (template-attribute-accessor a)) target-name)))
                      (all-type-attributes type-name))))
         (when errorp
           (error 'no-function-named
                  :name attr-designator
                  :entity-type type-name
                  :message (format nil "No Statice attribute ~S on entity type ~S."
                                   attr-designator type-name)))))
    (errorp
     (error 'no-function-named
            :name attr-designator
            :entity-type type-name
            :message (format nil "Invalid Statice attribute designator ~S." attr-designator)))))

(defun topo-sort-entity-types (type-names)
  "Topologically sort TYPE-NAMES so parents precede children. Signals an error on unresolved cycles."
  (let ((set (make-hash-table :test 'eq))
        (visited (make-hash-table :test 'eq))
        (visiting (make-hash-table :test 'eq))
        (result '()))
    (dolist (tn type-names)
      (unless (gethash tn *template-entity-types*)
        (error 'statice-error :message (format nil "Entity type ~S in schema is not defined." tn)))
      (setf (gethash tn set) t))
    (labels ((visit (tn)
               (when (gethash tn visiting)
                 (error 'statice-error
                        :message (format nil "Inheritance cycle detected involving Statice entity type ~S." tn)))
               (unless (gethash tn visited)
                 (setf (gethash tn visiting) t)
                 (let ((et (get-template-entity-type tn)))
                   (dolist (p (template-entity-type-parent-names et))
                     (when (gethash p *template-entity-types*)
                       (visit p))))
                 (remhash tn visiting)
                 (setf (gethash tn visited) t)
                 (push tn result))))
      (dolist (tn type-names)
        (visit tn)))
    (nreverse result)))

;;; Registration helpers

(defun register-template-schema (name type-names)
  (incf *schema-table-version*)
  (setf (gethash name *template-schemas*)
        (make-template-schema :name name
                              :type-names (copy-list type-names)
                              :version *schema-table-version*))
  nil)

(defun register-template-entity-type (name parent-names prefix constructor multiple-indexes doc attributes)
  (incf *schema-table-version*)
  (let* ((slug (symbol->slug name))
         (et (make-template-entity-type :name name
                                        :slug slug
                                        :parent-names (copy-list parent-names)
                                        :attributes attributes
                                        :prefix prefix
                                        :constructor constructor
                                        :multiple-indexes multiple-indexes
                                        :documentation doc
                                        :version *schema-table-version*)))
    (setf (gethash name *template-entity-types*) et
          (gethash slug *template-entity-types-by-slug*) et)
    (dolist (a attributes)
      (setf (gethash (template-attribute-accessor a) *accessor-registry*) a)
      (when (template-attribute-inverse a)
        (setf (gethash (template-attribute-inverse a) *inverse-registry*) a)))
    et))

;;; Cartulary predicate-spec conversion

(defun template-attribute->cartulary-spec (attr owner-slug)
  "Convert a TEMPLATE-ATTRIBUTE to a Cartulary define-type / update-type predicate spec plist."
  (let* ((val-type (template-attribute-value-type attr))
         (entity-p (entity-value-type-p val-type))
         (cardinality (if (template-attribute-set-p attr) :multi :single))
         (value-kind (if entity-p :entity :literal))
         (literal-dt (unless entity-p
                       (ecase val-type
                         (:integer :integer)
                         (:decimal :decimal)
                         (:boolean :boolean)
                         (:string :string)
                         (:symbol :string))))
         (range-types (when entity-p (list (symbol->slug val-type))))
         (inverse (when entity-p (template-attribute-inverse-slug attr))))
    (append (list :slug (template-attribute-slug attr)
                  :cardinality cardinality
                  :value-kind value-kind
                  :domain-types (list owner-slug)
                  :unique (template-attribute-unique-p attr)
                  :read-only (template-attribute-read-only-p attr))
            (when literal-dt (list :literal-datatype literal-dt))
            (when range-types (list :range-types range-types))
            (when inverse (list :inverse inverse))
            (when (template-attribute-documentation attr)
              (list :description (template-attribute-documentation attr))))))

;;; Public macros: DEFINE-SCHEMA and DEFINE-ENTITY-TYPE

(defmacro define-schema (schema-name entity-types)
  "Register a named Statice template schema at compile, load, and evaluation time."
  (let ((sname (if (and (consp schema-name) (eq (first schema-name) 'quote))
                   (progn (warn "DEFINE-SCHEMA: unwrapping quoted schema name ~S." schema-name)
                          (second schema-name))
                   schema-name))
        (types (if (and (consp entity-types) (eq (first entity-types) 'quote))
                   (progn (warn "DEFINE-SCHEMA: unwrapping quoted entity type list ~S." entity-types)
                          (second entity-types))
                   entity-types)))
    (unless (and (symbolp sname) (not (null sname)) (not (keywordp sname)))
      (error "DEFINE-SCHEMA: invalid schema name ~S." sname))
    (unless (and (listp types) (every (lambda (x) (and (symbolp x) (not (null x)) (not (keywordp x)))) types))
      (error "DEFINE-SCHEMA: entity-types must be a list of symbols, got ~S." types))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (register-template-schema ',sname ',types))))

(defmacro define-entity-type (type-name (&rest parent-types) (&rest attribute-clauses) &rest options)
  "Define a Statice persistent entity type, CLOS handle class, constructor, accessors, and inverse readers."
  (unless (and (symbolp type-name) (not (null type-name)) (not (keywordp type-name)))
    (error "DEFINE-ENTITY-TYPE: invalid type name ~S." type-name))
  (unless (every (lambda (p) (and (symbolp p) (not (null p)) (not (keywordp p)))) parent-types)
    (error "DEFINE-ENTITY-TYPE: invalid parent types ~S." parent-types))
  (let* ((pkg (symbol-package type-name))
         (prefix (concatenate 'string (symbol-name type-name) "-"))
         (constructor (intern (concatenate 'string "MAKE-" (symbol-name type-name)) pkg))
         (multiple-indexes '())
         (doc nil))
    (dolist (opt options)
      (unless (consp opt)
        (error "DEFINE-ENTITY-TYPE: malformed option ~S on ~S." opt type-name))
      (case (first opt)
        (:conc-name
         (let ((val (second opt)))
           (setf prefix (cond ((null val) "")
                              ((stringp val) (string-upcase val))
                              ((symbolp val) (symbol-name val))
                              (t (error "Invalid :CONC-NAME ~S." val))))))
        (:constructor
         (setf constructor (second opt)))
        ((:multiple-index :multiple-index-exact)
         (push opt multiple-indexes))
        (:documentation
         (setf doc (second opt)))
        ((:area :own-cluster :type-set :instance-variables :default-initargs :init-keywords)
         nil)
        (otherwise
         (error "Unknown DEFINE-ENTITY-TYPE option ~S on ~S." opt type-name))))
    (let* ((parsed-attrs (mapcar (lambda (cl) (validate-attribute-clause cl type-name prefix pkg))
                                 attribute-clauses))
           (superclasses (if parent-types
                             (append parent-types (list 'statice-handle))
                             (list 'statice-handle))))
      `(progn
         (defclass ,type-name ,superclasses ()
           ,@(when doc `((:documentation ,doc))))
         (eval-when (:compile-toplevel :load-toplevel :execute)
           (register-template-entity-type
            ',type-name
            ',parent-types
            ,prefix
            ',constructor
            ',(nreverse multiple-indexes)
            ,doc
            (list
             ,@(loop for a in parsed-attrs
                     collect `(make-template-attribute
                               :name ',(getf a :name)
                               :slug ,(getf a :slug)
                               :owner-type ',type-name
                               :accessor ',(getf a :accessor)
                               :raw-type-spec ',(getf a :raw-type-spec)
                               :value-type ',(getf a :value-type)
                               :set-p ,(getf a :set-p)
                               :unique-p ,(getf a :unique-p)
                               :initform ',(getf a :initform)
                               :initform-p ,(getf a :initform-p)
                               :initfunction ,(when (getf a :initform-p)
                                                `(lambda () ,(getf a :initform)))
                               :inverse ',(getf a :inverse)
                               :inverse-slug ,(getf a :inverse-slug)
                               :read-only-p ,(getf a :read-only-p)
                               :no-nulls-p ,(getf a :no-nulls-p)
                               :index-p ,(getf a :index-p)
                               :inverse-index-p ,(getf a :inverse-index-p)
                               :inverse-index-exact-p ,(getf a :inverse-index-exact-p)
                               :cached-p ,(getf a :cached-p)
                               :documentation ,(getf a :documentation))))))
         ,@(when constructor
             `((defun ,constructor (&rest initargs)
                 (apply #'make-entity ',type-name initargs))))
         ,@(loop for a in parsed-attrs
                 for acc = (getf a :accessor)
                 for ro = (getf a :read-only-p)
                 for inv = (getf a :inverse)
                 append
                 (append
                  `((defun ,acc (entity &key force-refresh)
                      (attribute-value entity ',acc :force-refresh force-refresh)))
                  (unless ro
                    `((defun (setf ,acc) (new-value entity)
                        (set-attribute-value entity ',acc new-value))))
                  (when inv
                    `((defun ,inv (target &key (exact t))
                        (inverse-attribute-value ',type-name ',acc target :exact exact))))))
         (get-template-entity-type ',type-name)))))
