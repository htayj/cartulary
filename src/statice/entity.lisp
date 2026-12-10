(in-package #:cartulary.statice)

;;; Entity handle resolution, attribute encoding/decoding, CRUD, sets, and inverses.

(defun resolve-entity-type-symbol (type-slug)
  (let ((et (gethash type-slug *template-entity-types-by-slug*)))
    (if et
        (template-entity-type-name et)
        'statice-handle)))

(defun get-or-make-handle (db qid &optional type-name)
  "Return the canonical STATICE-HANDLE for QID in DB."
  ;; Check tx-created handles first
  (when (tx-active-for-p db)
    (alexandria:when-let ((info (tx-created-entity-info *current-tx* qid)))
      (return-from get-or-make-handle (getf info :handle))))
  (alexandria:when-let ((existing (bt:with-lock-held ((database-lock db))
                                    (gethash qid (database-handles db)))))
    (return-from get-or-make-handle existing))
  ;; Resolve entity type under cluster lock OUTSIDE database-lock to maintain consistent lock order.
  (let* ((eff-type (or type-name
                       (engine:with-read-state (state (database-kb db) (database-cluster-id db))
                         (let ((ent (engine:wm-entity (engine:state-wm state) qid)))
                           (if (and ent (core:entity-type-slug ent))
                               (resolve-entity-type-symbol (core:entity-type-slug ent))
                               'statice-handle)))))
         (class-name (if (find-class eff-type nil) eff-type 'statice-handle)))
    (bt:with-lock-held ((database-lock db))
      (or (gethash qid (database-handles db))
          (setf (gethash qid (database-handles db))
                (make-instance class-name
                               :database db
                               :qid qid
                               :type-name eff-type))))))

(defun ensure-valid-handle (entity &optional expected-type)
  (unless (typep entity 'statice-handle)
    (error 'wrong-type-entity
           :entity entity
           :expected-type (or expected-type 'statice-handle)
           :actual-type (type-of entity)
           :message (format nil "~S is not a Statice entity handle." entity)))
  (let ((db (require-database (handle-database entity))))
    (when (or (handle-deleted-p entity)
              (and (tx-active-for-p db) (tx-entity-deleted-p *current-tx* (entity-qid entity))))
      (error 'statice-error :message (format nil "Entity ~A has been deleted." (entity-qid entity))))
    (when (and expected-type (not (entity-type-subtype-p (entity-type-of entity) expected-type)))
      (error 'wrong-type-entity
             :entity entity
             :expected-type expected-type
             :actual-type (entity-type-of entity)
             :message (format nil "Entity ~A has type ~S, expected ~S."
                              (entity-qid entity) (entity-type-of entity) expected-type)))
    db))

;;; Value type validation & Cartulary object-ref encoding/decoding

(defun validate-and-encode-value (attr value db)
  "Validate VALUE against ATTR's declared value-type and encode as a Cartulary OBJECT-REF."
  (let ((vtype (template-attribute-value-type attr)))
    (cond
      ((entity-value-type-p vtype)
       (unless (and (typep value 'statice-handle)
                    (entity-type-subtype-p (entity-type-of value) vtype))
         (error 'wrong-type-value
                :attribute (template-attribute-accessor attr)
                :expected-type vtype
                :value value
                :message (format nil "Attribute ~S expects entity of type ~S, got ~S."
                                 (template-attribute-accessor attr) vtype value)))
       (ensure-valid-handle value vtype)
       (unless (eq (handle-database value) db)
         (error 'statice-error
                :message (format nil "Cross-database entity reference ~A is not allowed." (entity-qid value))))
       (core:make-entity-object (entity-qid value)))
      ((eq vtype :integer)
       (unless (integerp value)
         (error 'wrong-type-value
                :attribute (template-attribute-accessor attr) :expected-type 'integer :value value
                :message (format nil "Attribute ~S expects INTEGER, got ~S."
                                 (template-attribute-accessor attr) value)))
       (core:make-literal-object value :integer))
      ((eq vtype :decimal)
       (unless (realp value)
         (error 'wrong-type-value
                :attribute (template-attribute-accessor attr) :expected-type 'real :value value
                :message (format nil "Attribute ~S expects REAL/FLOAT, got ~S."
                                 (template-attribute-accessor attr) value)))
       (core:make-literal-object value :decimal))
      ((eq vtype :boolean)
       (unless (or (eq value t) (null value))
         (error 'wrong-type-value
                :attribute (template-attribute-accessor attr) :expected-type 'boolean :value value
                :message (format nil "Attribute ~S expects BOOLEAN (T or NIL), got ~S."
                                 (template-attribute-accessor attr) value)))
       (core:make-literal-object (and value t) :boolean))
      ((eq vtype :string)
       (unless (stringp value)
         (error 'wrong-type-value
                :attribute (template-attribute-accessor attr) :expected-type 'string :value value
                :message (format nil "Attribute ~S expects STRING, got ~S."
                                 (template-attribute-accessor attr) value)))
       (core:make-literal-object value :string))
      ((eq vtype :symbol)
       (unless (symbolp value)
         (error 'wrong-type-value
                :attribute (template-attribute-accessor attr) :expected-type 'symbol :value value
                :message (format nil "Attribute ~S expects SYMBOL, got ~S."
                                 (template-attribute-accessor attr) value)))
       (core:make-literal-object (format nil "~A::~A" (package-name (symbol-package value)) (symbol-name value))
                                 :string))
      (t
       (core:make-literal-object value :json)))))

(defun decode-object-ref (attr obj-ref db)
  "Decode a Cartulary OBJECT-REF back to a Lisp value / STATICE-HANDLE according to ATTR."
  (let ((vtype (template-attribute-value-type attr)))
    (cond
      ((core:absent-object-p obj-ref) nil)
      ((core:entity-object-p obj-ref)
       (get-or-make-handle db (core:object-qid obj-ref)))
      ((core:literal-object-p obj-ref)
       (let ((raw (core:object-literal-value obj-ref)))
         (cond ((eq vtype :boolean) (and raw t))
               ((and (eq vtype :symbol) (stringp raw))
                (let ((sep (search "::" raw)))
                  (if sep
                      (let ((pkg (find-package (subseq raw 0 sep))))
                        (if pkg
                            (intern (subseq raw (+ sep 2)) pkg)
                            (intern (subseq raw (+ sep 2)))))
                      (intern (string-upcase raw)))))
               (t raw))))
      (t obj-ref))))

;;; Uniqueness enforcement across committed WM + active TX overlay

(defun check-unique-constraint (db wm attr subject-qid obj-ref)
  "Verify that no OTHER live entity holds OBJ-REF for unique attribute ATTR."
  (when (template-attribute-unique-p attr)
    (let* ((pred-slug (template-attribute-slug attr))
           (okey (engine:object-ref-key obj-ref))
           (tx (when (tx-active-for-p db) *current-tx*))
           (candidates (make-hash-table :test 'equal)))
      ;; 1. Collect all entities that have a committed fact with this predicate & value
      (dolist (f (engine:wm-facts-with-predicate wm pred-slug))
        (let ((s (core:fact-subject f)))
          (when (and (string/= s subject-qid)
                     (not (tx-entity-deleted-p tx s)))
            (setf (gethash s candidates) t))))
      ;; 2. Collect all entities modified for this predicate inside the active TX
      (when tx
        (dolist (frame (tx-frames tx))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (when (and (string= (cdr k) pred-slug)
                                (string/= (car k) subject-qid)
                                (not (tx-entity-deleted-p tx (car k))))
                       (setf (gethash (car k) candidates) t)))
                   (tx-frame-scalar-writes frame))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (when (and (string= (cdr k) pred-slug)
                                (string/= (car k) subject-qid)
                                (not (tx-entity-deleted-p tx (car k))))
                       (setf (gethash (car k) candidates) t)))
                   (tx-frame-set-adds frame))
          (maphash (lambda (k v)
                     (declare (ignore v))
                     (when (and (string= (cdr k) pred-slug)
                                (string/= (car k) subject-qid)
                                (not (tx-entity-deleted-p tx (car k))))
                       (setf (gethash (car k) candidates) t)))
                   (tx-frame-set-replaces frame))))
      ;; 3. Check effective value of every candidate
      (maphash (lambda (other-qid v)
                 (declare (ignore v))
                 (if (template-attribute-set-p attr)
                     (let ((smap (tx-effective-set-map tx wm other-qid pred-slug)))
                       (when (nth-value 1 (gethash okey smap))
                         (error 'unique-violation
                                :attribute (template-attribute-accessor attr)
                                :value (decode-object-ref attr obj-ref db)
                                :existing-entity (get-or-make-handle db other-qid)
                                :message (format nil "Unique constraint violated on ~S: value already held by ~A."
                                                 (template-attribute-accessor attr) other-qid))))
                     (multiple-value-bind (other-obj present) (tx-effective-scalar tx wm other-qid pred-slug)
                       (when (and present (string= (engine:object-ref-key other-obj) okey))
                         (error 'unique-violation
                                :attribute (template-attribute-accessor attr)
                                :value (decode-object-ref attr obj-ref db)
                                :existing-entity (get-or-make-handle db other-qid)
                                :message (format nil "Unique constraint violated on ~S: value already held by ~A."
                                                 (template-attribute-accessor attr) other-qid))))))
               candidates))))

;;; Attribute reading & writing

(defun attribute-value (entity-handle attribute &key into force-refresh)
  "Read ATTRIBUTE of ENTITY-HANDLE.
For scalar attributes, returns (values value non-null-p) distinguishing present NIL boolean from null.
For set-valued attributes, returns a list of members."
  (declare (ignore force-refresh))
  (let* ((db (ensure-valid-handle entity-handle))
         (attr (resolve-attribute (entity-type-of entity-handle) attribute))
         (qid (entity-qid entity-handle))
         (pred-slug (template-attribute-slug attr))
         (tx (when (tx-active-for-p db) *current-tx*)))
    (ensure-valid-handle entity-handle (template-attribute-owner-type attr))
    (engine:with-read-state (state (database-kb db) (database-cluster-id db))
      (let ((wm (engine:state-wm state)))
        (cond
          ((template-attribute-set-p attr)
           (when (stringp into)
             (error 'statice-error :message ":INTO string buffer is not supported for set-valued attributes."))
           (let ((smap (tx-effective-set-map tx wm qid pred-slug))
                 (out '()))
             (maphash (lambda (k obj-ref)
                        (declare (ignore k))
                        (push (decode-object-ref attr obj-ref db) out))
                      smap)
             (nreverse out)))
          (t
           (multiple-value-bind (obj-ref present-p) (tx-effective-scalar tx wm qid pred-slug)
             (if present-p
                 (values (decode-object-ref attr obj-ref db) t)
                 (values nil nil)))))))))

(defun attribute-value-null-p (entity-handle attribute &key force-refresh)
  "Return T if scalar ATTRIBUTE of ENTITY-HANDLE is null (absent), NIL if present (including boolean NIL)."
  (declare (ignore force-refresh))
  (let* ((db (ensure-valid-handle entity-handle))
         (attr (resolve-attribute (entity-type-of entity-handle) attribute)))
    (ensure-valid-handle entity-handle (template-attribute-owner-type attr))
    (if (template-attribute-set-p attr)
        nil
        (let ((tx (when (tx-active-for-p db) *current-tx*)))
          (engine:with-read-state (state (database-kb db) (database-cluster-id db))
            (not (nth-value 1 (tx-effective-scalar tx (engine:state-wm state) (entity-qid entity-handle)
                                                   (template-attribute-slug attr)))))))))

(defun %write-scalar-in-tx (db entity-handle attr new-value &key allow-read-only)
  (tx-require-writable)
  (when (and (not allow-read-only) (template-attribute-read-only-p attr))
    (error 'read-only-attribute
           :attribute (template-attribute-accessor attr)
           :entity entity-handle
           :message (format nil "Attribute ~S is read-only." (template-attribute-accessor attr))))
  (let* ((qid (entity-qid entity-handle))
         (pred-slug (template-attribute-slug attr))
         (obj-ref (validate-and-encode-value attr new-value db)))
    (engine:with-read-state (state (database-kb db) (database-cluster-id db))
      (check-unique-constraint db (engine:state-wm state) attr qid obj-ref))
    (setf (gethash (cons qid pred-slug) (tx-frame-scalar-writes (tx-top-frame)))
          (list :value obj-ref))
    new-value))

(defun %replace-set-in-tx (db entity-handle attr new-list &key allow-read-only)
  (tx-require-writable)
  (when (and (not allow-read-only) (template-attribute-read-only-p attr))
    (error 'read-only-attribute
           :attribute (template-attribute-accessor attr)
           :entity entity-handle
           :message (format nil "Attribute ~S is read-only." (template-attribute-accessor attr))))
  (unless (listp new-list)
    (error 'wrong-type-value
           :attribute (template-attribute-accessor attr)
           :expected-type 'list
           :value new-list
           :message (format nil "Set-valued attribute ~S requires a list, got ~S."
                            (template-attribute-accessor attr) new-list)))
  (let* ((qid (entity-qid entity-handle))
         (pred-slug (template-attribute-slug attr))
         (key (cons qid pred-slug))
         (frame (tx-top-frame))
         (rep (make-hash-table :test 'equal)))
    (engine:with-read-state (state (database-kb db) (database-cluster-id db))
      (let ((wm (engine:state-wm state)))
        (dolist (elem new-list)
          (let ((obj-ref (validate-and-encode-value attr elem db)))
            (check-unique-constraint db wm attr qid obj-ref)
            (setf (gethash (engine:object-ref-key obj-ref) rep) obj-ref)))))
    (setf (gethash key (tx-frame-set-replaces frame)) rep)
    (remhash key (tx-frame-set-adds frame))
    (remhash key (tx-frame-set-removes frame))
    new-list))

(defun set-attribute-value (entity-handle attribute new-value)
  "Write NEW-VALUE to ATTRIBUTE of ENTITY-HANDLE (inside active transaction or implicit tx)."
  (let* ((db (ensure-valid-handle entity-handle))
         (attr (resolve-attribute (entity-type-of entity-handle) attribute)))
    (ensure-valid-handle entity-handle (template-attribute-owner-type attr))
    (flet ((do-write ()
             (if (template-attribute-set-p attr)
                 (%replace-set-in-tx db entity-handle attr new-value)
                 (%write-scalar-in-tx db entity-handle attr new-value))))
      (if (tx-active-for-p db)
          (do-write)
          (with-current-database (db)
            (with-transaction () (do-write)))))))

(defun (setf attribute-value) (new-value entity-handle attribute)
  (set-attribute-value entity-handle attribute new-value))

(defun set-attribute-value-to-null (entity-handle attribute)
  "Set scalar ATTRIBUTE of ENTITY-HANDLE to null (absent). Rejects read-only, no-nulls, and set attributes."
  (let* ((db (ensure-valid-handle entity-handle))
         (attr (resolve-attribute (entity-type-of entity-handle) attribute)))
    (ensure-valid-handle entity-handle (template-attribute-owner-type attr))
    (when (template-attribute-set-p attr)
      (error 'statice-error :message (format nil "Cannot set set-valued attribute ~S to null." attribute)))
    (when (template-attribute-read-only-p attr)
      (error 'read-only-attribute
             :attribute (template-attribute-accessor attr) :entity entity-handle
             :message (format nil "Attribute ~S is read-only." (template-attribute-accessor attr))))
    (when (template-attribute-no-nulls-p attr)
      (error 'no-nulls-violation
             :attribute (template-attribute-accessor attr) :entity entity-handle
             :message (format nil "Attribute ~S does not allow nulls (:NO-NULLS)." (template-attribute-accessor attr))))
    (flet ((do-null ()
             (tx-require-writable)
             (setf (gethash (cons (entity-qid entity-handle) (template-attribute-slug attr))
                            (tx-frame-scalar-writes (tx-top-frame)))
                   (list :null))
             t))
      (if (tx-active-for-p db)
          (do-null)
          (with-current-database (db)
            (with-transaction () (do-null)))))))

;;; Set-valued mutations: ADD-TO-SET* / DELETE-FROM-SET* and literal macros

(defun add-to-set* (entity-handle attribute value)
  "Add VALUE to set-valued ATTRIBUTE of ENTITY-HANDLE."
  (let* ((db (ensure-valid-handle entity-handle))
         (attr (resolve-attribute (entity-type-of entity-handle) attribute)))
    (ensure-valid-handle entity-handle (template-attribute-owner-type attr))
    (unless (template-attribute-set-p attr)
      (error 'statice-error :message (format nil "Attribute ~S is not set-valued." attribute)))
    (when (template-attribute-read-only-p attr)
      (error 'read-only-attribute
             :attribute (template-attribute-accessor attr) :entity entity-handle
             :message (format nil "Attribute ~S is read-only." (template-attribute-accessor attr))))
    (flet ((do-add ()
             (tx-require-writable)
             (let* ((qid (entity-qid entity-handle))
                    (pred-slug (template-attribute-slug attr))
                    (key (cons qid pred-slug))
                    (obj-ref (validate-and-encode-value attr value db))
                    (okey (engine:object-ref-key obj-ref))
                    (frame (tx-top-frame)))
               (engine:with-read-state (state (database-kb db) (database-cluster-id db))
                 (check-unique-constraint db (engine:state-wm state) attr qid obj-ref))
               (alexandria:when-let ((rems (gethash key (tx-frame-set-removes frame))))
                 (remhash okey rems))
               (let ((rep (gethash key (tx-frame-set-replaces frame))))
                 (if rep
                     (setf (gethash okey rep) obj-ref)
                     (setf (gethash okey (ensure-subtable (tx-frame-set-adds frame) key)) obj-ref)))
               value)))
      (if (tx-active-for-p db)
          (do-add)
          (with-current-database (db)
            (with-transaction () (do-add)))))))

(defun delete-from-set* (entity-handle attribute value)
  "Remove VALUE from set-valued ATTRIBUTE of ENTITY-HANDLE. Signals ENTITY-NOT-FOUND-IN-SET if absent."
  (let* ((db (ensure-valid-handle entity-handle))
         (attr (resolve-attribute (entity-type-of entity-handle) attribute)))
    (ensure-valid-handle entity-handle (template-attribute-owner-type attr))
    (unless (template-attribute-set-p attr)
      (error 'statice-error :message (format nil "Attribute ~S is not set-valued." attribute)))
    (when (template-attribute-read-only-p attr)
      (error 'read-only-attribute
             :attribute (template-attribute-accessor attr) :entity entity-handle
             :message (format nil "Attribute ~S is read-only." (template-attribute-accessor attr))))
    (flet ((do-del ()
             (tx-require-writable)
             (let* ((qid (entity-qid entity-handle))
                    (pred-slug (template-attribute-slug attr))
                    (key (cons qid pred-slug))
                    (obj-ref (validate-and-encode-value attr value db))
                    (okey (engine:object-ref-key obj-ref))
                    (current (engine:with-read-state (state (database-kb db) (database-cluster-id db))
                               (tx-effective-set-map *current-tx* (engine:state-wm state) qid pred-slug)))
                    (frame (tx-top-frame)))
               (unless (nth-value 1 (gethash okey current))
                 (error 'entity-not-found-in-set
                        :entity entity-handle
                        :attribute (template-attribute-accessor attr)
                        :value value
                        :message (format nil "Value ~S is not in set ~S of ~A."
                                         value (template-attribute-accessor attr) qid)))
               (alexandria:when-let ((adds (gethash key (tx-frame-set-adds frame))))
                 (remhash okey adds))
               (let ((rep (gethash key (tx-frame-set-replaces frame))))
                 (if rep
                     (remhash okey rep)
                     (setf (gethash okey (ensure-subtable (tx-frame-set-removes frame) key)) t)))
               value)))
      (if (tx-active-for-p db)
          (do-del)
          (with-current-database (db)
            (with-transaction () (do-del)))))))

(defmacro add-to-set (set-accessor-call value)
  (unless (and (consp set-accessor-call) (= 2 (length set-accessor-call)) (symbolp (first set-accessor-call)))
    (error "ADD-TO-SET expects (accessor entity-form), got ~S." set-accessor-call))
  (let ((acc (first set-accessor-call))
        (ent-form (second set-accessor-call)))
    `(add-to-set* ,ent-form ',acc ,value)))

(defmacro delete-from-set (set-accessor-call value)
  (unless (and (consp set-accessor-call) (= 2 (length set-accessor-call)) (symbolp (first set-accessor-call)))
    (error "DELETE-FROM-SET expects (accessor entity-form), got ~S." set-accessor-call))
  (let ((acc (first set-accessor-call))
        (ent-form (second set-accessor-call)))
    `(delete-from-set* ,ent-form ',acc ,value)))

;;; Inverse attribute lookup

(defun inverse-attribute-value (entity-type attribute value &key (exact t) (database (current-database)))
  "Find entities of ENTITY-TYPE whose ATTRIBUTE matches VALUE.
Returns a single entity handle (or NIL) when ATTRIBUTE is :UNIQUE, otherwise a list of handles."
  (let* ((db (require-database database))
         (attr (resolve-attribute entity-type attribute))
         (pred-slug (template-attribute-slug attr))
         (tx (when (tx-active-for-p db) *current-tx*))
         (type-slug (template-entity-type-slug (get-template-entity-type entity-type)))
         (matches '())
         (seen (make-hash-table :test 'equal)))
    (engine:with-read-state (state (database-kb db) (database-cluster-id db))
      (let* ((wm (engine:state-wm state))
             (target-types (engine:wm-type-descendants wm type-slug)))
        (labels ((value-matches-p (actual)
                   (cond ((and (typep value 'statice-handle) (typep actual 'statice-handle))
                          (string= (entity-qid value) (entity-qid actual)))
                         ((and (stringp value) (stringp actual))
                          (if exact (string= value actual) (string-equal value actual)))
                         ((and (realp value) (realp actual))
                          (= value actual))
                         (t (equal value actual))))
                 (check-entity (qid)
                   (unless (or (gethash qid seen) (tx-entity-deleted-p tx qid))
                     (setf (gethash qid seen) t)
                     (let ((handle (get-or-make-handle db qid)))
                       (when (entity-type-subtype-p (entity-type-of handle) entity-type)
                         (if (template-attribute-set-p attr)
                             (when (some #'value-matches-p (attribute-value handle attr))
                               (push handle matches))
                             (multiple-value-bind (val present) (attribute-value handle attr)
                               (when (and present (value-matches-p val))
                                 (push handle matches)))))))))
          ;; Indexed committed-WM lookup: O(1) via wm-facts-referencing for entity values,
          ;; or wm-facts-with-predicate for literal values.
          (if (typep value 'statice-handle)
              (dolist (f (engine:wm-facts-referencing wm (entity-qid value)))
                (when (string= (core:fact-predicate f) pred-slug)
                  (check-entity (core:fact-subject f))))
              (dolist (f (engine:wm-facts-with-predicate wm pred-slug))
                (check-entity (core:fact-subject f))))
          ;; Also inspect uncommitted tx-created entities and dirty tx writes to PRED-SLUG
          (when tx
            (dolist (frame (tx-frames tx))
              (maphash (lambda (qid info)
                         (when (member (getf info :type) target-types :test #'string=)
                           (check-entity qid)))
                       (tx-frame-created-entities frame))
              (dolist (table (list (tx-frame-scalar-writes frame)
                                   (tx-frame-set-replaces frame)
                                   (tx-frame-set-adds frame)))
                (maphash (lambda (key val)
                           (declare (ignore val))
                           (when (string= (cdr key) pred-slug)
                             (check-entity (car key))))
                         table)))))))
    (let ((ordered (sort matches #'string< :key #'entity-qid)))
      (if (template-attribute-unique-p attr)
          (first ordered)
          ordered))))

;;; Entity creation & deletion

(defun allocate-entity-slug (db type-slug)
  (engine:with-read-state (state (database-kb db) (database-cluster-id db))
    (let ((wm (engine:state-wm state)))
      (bt:with-lock-held ((database-lock db))
        (incf (database-id-counter db))
        (loop for n = (database-id-counter db) then (incf (database-id-counter db))
              for slug = (format nil "~A-~D" type-slug n)
              for qid = (core:make-qid (database-cluster-id db) slug)
              unless (or (engine:wm-entity wm qid)
                         (and (tx-active-for-p db) (tx-created-entity-info *current-tx* qid)))
                return slug)))))

(defun match-initarg-to-attribute (keyword attrs)
  (let ((kname (symbol-name keyword)))
    (or (find-if (lambda (a) (string-equal (symbol-name (template-attribute-name a)) kname)) attrs)
        (find-if (lambda (a) (string-equal (symbol-name (template-attribute-accessor a)) kname)) attrs))))

(defun make-entity (type-name &rest initargs)
  "Create a new persistent entity of TYPE-NAME in the current database."
  (let* ((db (require-database))
         (et (get-template-entity-type type-name))
         (attrs (all-type-attributes type-name))
         (supplied (make-hash-table :test 'eq))
         (canonical-name nil))
    (unless (evenp (length initargs))
      (error 'statice-error :message (format nil "Odd-length initargs to MAKE-ENTITY ~S: ~S." type-name initargs)))
    ;; Validate initargs before touching tx state
    (loop for (k v) on initargs by #'cddr
          do (unless (keywordp k)
               (error 'statice-error :message (format nil "Initarg ~S to MAKE-ENTITY must be a keyword." k)))
             (if (eq k :canonical-name)
                 (setf canonical-name v)
                 (let ((attr (match-initarg-to-attribute k attrs)))
                   (unless attr
                     (error 'no-function-named
                            :name k :entity-type type-name
                            :message (format nil "Unknown initarg ~S for entity type ~S." k type-name)))
                   (setf (gethash attr supplied) (cons t v)))))
    (flet ((do-create ()
             (tx-require-writable)
             (let* ((slug (allocate-entity-slug db (template-entity-type-slug et)))
                    (qid (core:make-qid (database-cluster-id db) slug))
                    (class-name (if (find-class type-name nil) type-name 'statice-handle))
                    (handle (make-instance class-name
                                           :database db
                                           :qid qid
                                           :type-name type-name)))
               (setf (gethash qid (tx-frame-created-entities (tx-top-frame)))
                     (list :slug slug
                           :type (template-entity-type-slug et)
                           :type-name type-name
                           :canonical-name (or canonical-name slug)
                           :handle handle))
               ;; Populate attributes (supplied value, or initform, or check :no-nulls)
               (dolist (attr attrs)
                 (let ((entry (gethash attr supplied)))
                   (cond
                     (entry
                      (if (template-attribute-set-p attr)
                          (%replace-set-in-tx db handle attr (cdr entry) :allow-read-only t)
                          (%write-scalar-in-tx db handle attr (cdr entry) :allow-read-only t)))
                     ((template-attribute-initform-p attr)
                      (let ((val (funcall (template-attribute-initfunction attr))))
                        (if (template-attribute-set-p attr)
                            (%replace-set-in-tx db handle attr val :allow-read-only t)
                            (%write-scalar-in-tx db handle attr val :allow-read-only t))))
                     ((template-attribute-no-nulls-p attr)
                      (error 'no-nulls-violation
                             :attribute (template-attribute-accessor attr)
                             :entity handle
                             :message (format nil "Required :NO-NULLS attribute ~S omitted in MAKE-ENTITY ~S."
                                              (template-attribute-accessor attr) type-name))))))
               handle)))
      (if (tx-active-for-p db)
          (do-create)
          (with-current-database (db)
            (with-transaction () (do-create)))))))

(defun find-no-nulls-referencing-facts (db wm target-qid)
  "Check if any live (committed or tx-pending) entity references TARGET-QID via a :NO-NULLS attribute."
  (let ((tx (when (tx-active-for-p db) *current-tx*))
        (pred-no-nulls (make-hash-table :test 'equal))
        (refs '()))
    (maphash (lambda (acc attr)
               (declare (ignore acc))
               (when (template-attribute-no-nulls-p attr)
                 (setf (gethash (template-attribute-slug attr) pred-no-nulls) attr)))
             *accessor-registry*)
    ;; Committed references
    (dolist (f (engine:wm-facts-referencing wm target-qid))
      (let ((subj (core:fact-subject f))
            (pred (core:fact-predicate f)))
        (when (and (string/= subj target-qid)
                   (not (tx-entity-deleted-p tx subj))
                   (gethash pred pred-no-nulls))
          ;; Verify it wasn't overwritten in tx
          (multiple-value-bind (cur present) (tx-effective-scalar tx wm subj pred)
            (when (and present (core:entity-object-p cur) (string= (core:object-qid cur) target-qid))
              (push (cons subj pred) refs))))))
    ;; Uncommitted scalar writes in tx
    (when tx
      (dolist (frame (tx-frames tx))
        (maphash (lambda (key write)
                   (destructuring-bind (subj . pred) key
                     (when (and (string/= subj target-qid)
                                (not (tx-entity-deleted-p tx subj))
                                (gethash pred pred-no-nulls)
                                (eq (first write) :value)
                                (core:entity-object-p (second write))
                                (string= (core:object-qid (second write)) target-qid))
                       (pushnew (cons subj pred) refs :test #'equal))))
                 (tx-frame-scalar-writes frame))))
    refs))

(defun delete-entity (entity-handle &rest args)
  "Delete ENTITY-HANDLE from DATABASE, honoring :NO-NULLS reference integrity and Cartulary DELETE-ENTITY.
Accepts optional positional DATABASE and/or keyword :DATABASE, :ON-REFERENCES."
  (let ((database nil)
        (plist args))
    (when (and args (not (keywordp (first args))))
      (setf database (first args)
            plist (rest args)))
    (destructuring-bind (&key (database database) on-references) plist
      (let* ((db (or database (current-database) (handle-database entity-handle)))
             (db (require-database db)))
        (ensure-valid-handle entity-handle)
        (let ((qid (entity-qid entity-handle)))
          (flet ((do-delete ()
                   (tx-require-writable)
                   (let* ((blocking (engine:with-read-state (state (database-kb db) (database-cluster-id db))
                                      (find-no-nulls-referencing-facts db (engine:state-wm state) qid)))
                          (eff-policy (cond (on-references on-references)
                                            (blocking :reject)
                                            (t :retract))))
                     (when (and blocking (eq eff-policy :reject))
                       (error 'entity-referenced-error
                              :entity entity-handle
                              :message (format nil "Cannot delete ~A: referenced by :NO-NULLS attribute(s) ~S."
                                               qid blocking)))
                     (setf (gethash qid (tx-frame-deleted-entities (tx-top-frame))) eff-policy)
                     t)))
            (if (tx-active-for-p db)
                (do-delete)
                (with-current-database (db)
                  (with-transaction () (do-delete))))))))))
