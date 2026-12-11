(in-package #:cartulary.core)

;;; Native Common Lisp in-memory snapshot exporter (:lisp) and safe non-eval round-trip importer.
;;; Emits clean, pretty-printed Common Lisp matching Cartulary's exact CLOS representation:
;;;   (in-package #:cartulary.core)
;;;   (make-cluster-snapshot :cluster (make-instance '<cluster-subclass> ...) :entities (list ...) ...)
;;; Directly evaluable in SBCL (package #:cartulary.core) AND safely parseable without CL:READ/CL:EVAL
;;; via LISP->SNAPSHOT using READ-SEXP-FORMS.

;;; Runtime helper for exported JSON hash-tables (directly callable when evaluating exported Lisp)

(defun lisp-alist-p (value)
  "True when VALUE is a non-empty proper list of (string . value) pairs."
  (and (consp value)
       (loop for cell on value
             always (and (consp (car cell))
                         (stringp (caar cell))
                         (or (null (cdr cell)) (consp (cdr cell)))))))

(defun lisp-hash-table (alist)
  "Construct an EQUAL hash-table from ALIST of (key . value) pairs,
recursively converting nested (string . value) alists and vectors."
  (labels ((normalize (value)
             (cond ((hash-table-p value) value)
                   ((lisp-alist-p value) (lisp-hash-table value))
                   ((and (vectorp value) (not (stringp value)))
                    (map 'vector #'normalize value))
                   (t value))))
    (let ((table (make-hash-table :test 'equal :size (max 1 (length alist)))))
      (loop for (key . val) in alist
            do (setf (gethash key table) (normalize val)))
      table)))

;;; Streaming Lisp pretty-printer

(defun write-lisp-spaces (count stream)
  (loop repeat (max 0 count) do (write-char #\Space stream)))

(defun write-lisp-string (text stream encoding)
  "Write TEXT directly to STREAM as a Common Lisp double-quoted string literal honoring ENCODING."
  (let ((encoded (encode-export-string text encoding)))
    (write-char #\" stream)
    (loop for c across encoded
          do (when (or (char= c #\\) (char= c #\"))
               (write-char #\\ stream))
             (write-char c stream))
    (write-char #\" stream)))

(defun write-lisp-keyword (keyword stream)
  (write-char #\: stream)
  (write-string (string-downcase (symbol-name keyword)) stream))

(defun write-lisp-number (value stream)
  (typecase value
    (integer (format stream "~D" value))
    (ratio (format stream "~D/~D" (numerator value) (denominator value)))
    (double-float
     (let ((*read-default-float-format* 'single-float))
       (prin1 value stream)))
    (single-float
     (write-string (lisp-single-float-literal value) stream))
    (t (prin1 value stream))))

(defun json-contains-hash-table-p (value)
  "True when VALUE is or contains any hash-table."
  (typecase value
    (hash-table t)
    ((and vector (not string))
     (some #'json-contains-hash-table-p value))
    (cons
     (or (json-contains-hash-table-p (car value))
         (json-contains-hash-table-p (cdr value))))
    (t nil)))

(defun json-quoted-datum-safe-p (value)
  "True when VALUE can be safely embedded inside a quoted alist passed to LISP-HASH-TABLE
without losing empty-object vs NIL distinctions or misclassifying raw lists as alists."
  (typecase value
    (hash-table
     (and (plusp (hash-table-count value))
          (block check
            (maphash (lambda (k v)
                       (unless (and (stringp k) (json-quoted-datum-safe-p v))
                         (return-from check nil)))
                     value)
            t)))
    ((and vector (not string))
     (every #'json-quoted-datum-safe-p value))
    (cons
     (and (not (lisp-alist-p value))
          (json-quoted-datum-safe-p (car value))
          (json-quoted-datum-safe-p (cdr value))))
    (t t)))

(defun json-hash-table-quoted-safe-p (table)
  "True when TABLE can be emitted as (lisp-hash-table '((k . v) ...))."
  (block check
    (maphash (lambda (k v)
               (unless (and (stringp k) (json-quoted-datum-safe-p v))
                 (return-from check nil)))
             table)
    t))

(declaim (ftype (function (t stream keyword integer) t) write-lisp-quoted-datum))

(defun write-lisp-quoted-alist (table stream encoding indent)
  "Stream TABLE as a sorted quoted alist ((k1 . v1) (k2 . v2) ...) starting at column INDENT."
  (let ((keys (sort (alexandria:hash-table-keys table) #'string<))
        (entry-indent (1+ indent)))
    (write-char #\( stream)
    (loop for key in keys
          for first = t then nil
          for val = (gethash key table)
          do (unless first
               (terpri stream)
               (write-lisp-spaces entry-indent stream))
             (write-char #\( stream)
             (write-lisp-string key stream encoding)
             (write-string " . " stream)
             (let ((val-indent (+ entry-indent 1 (length (encode-export-string key encoding)) 2 3)))
               (write-lisp-quoted-datum val stream encoding val-indent))
             (write-char #\) stream))
    (write-char #\) stream)))

(defun write-lisp-quoted-datum (value stream encoding indent)
  "Stream VALUE inside an already-quoted Common Lisp context."
  (cond
    ((stringp value) (write-lisp-string value stream encoding))
    ((realp value) (write-lisp-number value stream))
    ((eq value t) (write-string "t" stream))
    ((null value) (write-string "nil" stream))
    ((eq value 'null) (write-string "null" stream))
    ((keywordp value) (write-lisp-keyword value stream))
    ((hash-table-p value)
     (write-lisp-quoted-alist value stream encoding indent))
    ((and (vectorp value) (not (stringp value)))
     (let ((complex-p (some (lambda (x) (or (hash-table-p x) (and (vectorp x) (not (stringp x)))))
                            value))
           (elem-indent (+ indent 2)))
       (write-string "#(" stream)
       (loop for i below (length value)
             for elem = (aref value i)
             do (when (plusp i)
                  (if complex-p
                      (progn (terpri stream) (write-lisp-spaces elem-indent stream))
                      (write-char #\Space stream)))
                (write-lisp-quoted-datum elem stream encoding elem-indent))
       (write-char #\) stream)))
    ((consp value)
     (write-char #\( stream)
     (loop for cell = value then (cdr cell)
           for first = t then nil
           do (unless first (write-char #\Space stream))
              (write-lisp-quoted-datum (car cell) stream encoding (1+ indent))
              (cond ((null (cdr cell)) (return))
                    ((not (consp (cdr cell)))
                     (write-string " . " stream)
                     (write-lisp-quoted-datum (cdr cell) stream encoding (+ indent 3))
                     (return))))
     (write-char #\) stream))
    (t (prin1 value stream))))

(defun write-lisp-json-value (value stream encoding indent)
  "Stream any JSON-shaped value in evaluated Common Lisp context."
  (cond
    ((stringp value) (write-lisp-string value stream encoding))
    ((realp value) (write-lisp-number value stream))
    ((eq value t) (write-string "t" stream))
    ((null value) (write-string "nil" stream))
    ((eq value 'null) (write-string "'null" stream))
    ((keywordp value) (write-lisp-keyword value stream))
    ((hash-table-p value)
     (cond
       ((zerop (hash-table-count value))
        (write-string "(lisp-hash-table '())" stream))
       ((json-hash-table-quoted-safe-p value)
        (write-string "(lisp-hash-table '" stream)
        (write-lisp-quoted-alist value stream encoding (+ indent 18))
        (write-char #\) stream))
       (t
        (let ((keys (sort (alexandria:hash-table-keys value) #'string<))
              (pair-indent (+ indent 23)))
          (write-string "(lisp-hash-table (list " stream)
          (loop for key in keys
                for first = t then nil
                for val = (gethash key value)
                do (unless first
                     (terpri stream)
                     (write-lisp-spaces pair-indent stream))
                   (write-string "(cons " stream)
                   (write-lisp-string key stream encoding)
                   (write-char #\Space stream)
                   (let ((val-indent (+ pair-indent 6 (length (encode-export-string key encoding)) 2 1)))
                     (write-lisp-json-value val stream encoding val-indent))
                   (write-char #\) stream))
          (write-string "))" stream)))))
    ((and (vectorp value) (not (stringp value)))
     (if (not (json-contains-hash-table-p value))
         (write-lisp-quoted-datum value stream encoding indent)
         (let ((elem-indent (+ indent 8)))
           (write-string "(vector " stream)
           (loop for i below (length value)
                 for elem = (aref value i)
                 do (when (plusp i)
                      (terpri stream)
                      (write-lisp-spaces elem-indent stream))
                    (write-lisp-json-value elem stream encoding elem-indent))
           (write-char #\) stream))))
    ((consp value)
     (if (not (json-contains-hash-table-p value))
         (progn
           (write-char #\' stream)
           (write-lisp-quoted-datum value stream encoding (1+ indent)))
         (let ((elem-indent (+ indent 6)))
           (write-string "(list " stream)
           (loop for elem in value
                 for first = t then nil
                 do (unless first
                      (terpri stream)
                      (write-lisp-spaces elem-indent stream))
                    (write-lisp-json-value elem stream encoding elem-indent))
           (write-char #\) stream))))
    (t (prin1 value stream))))

(defun write-lisp-object-ref (object stream encoding indent)
  (cond
    ((entity-object-p object)
     (write-string "'(:entity " stream)
     (write-lisp-string (object-qid object) stream encoding)
     (write-char #\) stream))
    ((absent-object-p object)
     (write-string "'(:absent)" stream))
    ((literal-object-p object)
     (let ((val (object-literal-value object))
           (dt (object-literal-datatype object)))
       (if (json-contains-hash-table-p val)
           (progn
             (write-string "(list :literal " stream)
             (write-lisp-json-value val stream encoding (+ indent 15))
             (write-char #\Space stream)
             (if dt (write-lisp-keyword dt stream) (write-string "nil" stream))
             (write-char #\) stream))
           (progn
             (write-string "'(:literal " stream)
             (write-lisp-quoted-datum val stream encoding (+ indent 11))
             (write-char #\Space stream)
             (if dt (write-lisp-keyword dt stream) (write-string "nil" stream))
             (write-char #\) stream)))))
    (t (error "Invalid object-ref: ~S" object))))

(defun write-lisp-field-value (kind value stream encoding indent)
  (cond
    ((list-kind-p kind)
     (if (null value)
         (write-string "'()" stream)
         (let ((elem-kind (second kind)))
           (write-string "'(" stream)
           (loop for item in value
                 for first = t then nil
                 do (unless first (write-char #\Space stream))
                    (cond ((consp elem-kind) (write-lisp-keyword item stream))
                          ((stringp item) (write-lisp-string item stream encoding))
                          (t (write-lisp-quoted-datum item stream encoding (+ indent 2)))))
           (write-char #\) stream))))
    ((eq kind :weights)
     (if (null value)
         (write-string "'()" stream)
         (let ((pairs (sort (copy-list value) #'string< :key #'car)))
           (write-string "'(" stream)
           (loop for (cid . weight) in pairs
                 for first = t then nil
                 do (unless first (write-char #\Space stream))
                    (write-char #\( stream)
                    (write-lisp-string cid stream encoding)
                    (write-string " . " stream)
                    (if weight
                        (write-lisp-number weight stream)
                        (write-string "nil" stream))
                    (write-char #\) stream))
           (write-char #\) stream))))
    ((eq kind :boolean)
     (write-string (if value "t" "nil") stream))
    ((eq kind :object-ref)
     (write-lisp-object-ref value stream encoding indent))
    ((eq kind :json)
     (write-lisp-json-value value stream encoding indent))
    ((null value)
     (write-string "nil" stream))
    ((consp kind)
     (write-lisp-keyword value stream))
    ((member kind '(:string :timestamp :cluster-id :slug :qid :uuid))
     (write-lisp-string value stream encoding))
    ((member kind '(:integer :number :unit-interval))
     (write-lisp-number value stream))
    (t (write-lisp-json-value value stream encoding indent))))

(defun record-slot-initform (class slot-name)
  (let ((c (if (symbolp class) (find-class class) class)))
    (sb-mop:finalize-inheritance c)
    (let ((slot-def (find slot-name (sb-mop:class-slots c)
                          :key #'sb-mop:slot-definition-name)))
      (when slot-def
        (sb-mop:slot-definition-initform slot-def)))))

(defun write-lisp-record (record stream encoding indent)
  (let* ((class (class-of record))
         (class-sym (class-name class))
         (spec (record-spec-for record))
         (fields (record-spec-fields spec))
         (slot-indent (+ indent 2)))
    (write-lisp-spaces indent stream)
    (format stream "(make-instance '~(~A~)" class-sym)
    (dolist (field fields)
      (let* ((slot (field-slot field))
             (value (slot-value record slot))
             (emit-p (or (field-required field)
                         (not (null value))
                         (not (null (record-slot-initform class slot))))))
        (when emit-p
          (terpri stream)
          (write-lisp-spaces slot-indent stream)
          (let ((key-str (format nil ":~(~A~)" slot)))
            (write-string key-str stream)
            (write-char #\Space stream)
            (write-lisp-field-value (field-kind field) value stream encoding
                                    (+ slot-indent (length key-str) 1))))))
    (write-char #\) stream)))

(defun snapshot->lisp (snapshot stream &rest options &key &allow-other-keys)
  "Stream SNAPSHOT to STREAM as clean, pretty-printed Common Lisp matching Cartulary's exact
in-memory CLOS representation. Directly evaluable in #:cartulary.core and round-trippable via LISP->SNAPSHOT."
  (multiple-value-bind (prepared meta)
      (apply #'prepare-export-snapshot snapshot
             :default-status :all
             :default-encoding :utf8
             :default-dedup-anchors :inline
             :default-scope :full
             :apply-lossy-transform nil
             options)
    (let* ((encoding (getf meta :encoding))
           (scope (getf meta :scope))
           (cluster (snapshot-cluster prepared))
           (sorted-groups
             (loop for (nil . slot) in +snapshot-record-slots+
                   collect (cons slot
                                 (stable-sort (copy-list (slot-value prepared slot))
                                              #'string< :key #'record-sort-key)))))
      (format stream ";;;; Cartulary Lisp Snapshot~%")
      (format stream ";;;; Cluster: ~A (version ~D, layer: ~A, scope: ~A)~%"
              (cluster-id cluster)
              (cluster-version cluster)
              (vocab-string (cluster-layer-kind cluster))
              (vocab-string scope))
      (format stream ";;;; Counts: ~{~A~^, ~}~%~%"
              (loop for (slot . recs) in sorted-groups
                    collect (format nil "~D ~(~A~)" (length recs) slot)))
      (format stream "(in-package #:cartulary.core)~%~%")
      (format stream "(make-cluster-snapshot~%  :cluster~%")
      (write-lisp-record cluster stream encoding 2)
      (loop for (slot . recs) in sorted-groups
            when recs
              do (format stream "~%  :~(~A~)~%  (list" slot)
                 (dolist (rec recs)
                   (terpri stream)
                   (write-lisp-record rec stream encoding 4))
                 (write-char #\) stream))
      (format stream ")~%")))
  snapshot)

(defmethod write-snapshot ((format (eql :lisp)) snapshot stream &rest options)
  (apply #'snapshot->lisp snapshot stream
         (alexandria:remove-from-plist options :profile :mode :tms)))

;;; Safe non-eval parser: LISP->SNAPSHOT (uses READ-SEXP-FORMS; never calls CL:READ or CL:EVAL)

(defparameter *lisp-cluster-classes*
  '(general-cluster source-catalog-cluster synthesis-cluster app-design-cluster))

(defun sexp-sym-p (form name)
  (and (consp form) (eq (first form) :sym) (string-equal (second form) name)))

(defun sexp-quote-p (form)
  (and (consp form) (= (length form) 2) (sexp-sym-p (first form) "QUOTE")))

(defun sexp-kw-name (form field)
  "Extract the uppercase/lowercase name string of a keyword or (:KW name) without interning."
  (cond ((keywordp form) (symbol-name form))
        ((and (consp form) (eq (first form) :kw) (stringp (second form))) (second form))
        (t (invalid field "Expected a keyword in Lisp snapshot, got ~S." form))))

(defun sexp-null-symbol-p (form)
  (and (consp form) (eq (first form) :sym) (string-equal (second form) "NULL")))

(defun parse-lisp-quoted-json-datum (datum field)
  "Convert a quoted S-expression DATUM into a native Cartulary JSON datum without evaluating."
  (cond
    ((or (stringp datum) (realp datum) (eq datum t) (null datum) (keywordp datum))
     datum)
    ((sexp-null-symbol-p datum) 'null)
    ((and (vectorp datum) (not (stringp datum)))
     (map 'vector (lambda (item) (parse-lisp-quoted-json-datum item field)) datum))
    ((consp datum)
     (if (and (member (first datum) '(:sym :kw)) (null (cddr datum)) (stringp (second datum)))
         (invalid field "Unexpected symbol ~S inside quoted JSON datum." datum)
         (cons (parse-lisp-quoted-json-datum (car datum) field)
               (parse-lisp-quoted-json-datum (cdr datum) field))))
    (t (invalid field "Unsupported datum ~S inside Lisp snapshot JSON value." datum))))

(declaim (ftype (function (t t) t) parse-lisp-json-expr))

(defun parse-lisp-hash-table-form (arg field)
  "Safely parse the single argument to (lisp-hash-table ARG) into an EQUAL hash-table."
  (cond
    ((null arg) (make-hash-table :test 'equal))
    ((sexp-quote-p arg)
     (let ((raw-alist (second arg)))
       (cond
         ((null raw-alist) (make-hash-table :test 'equal))
         ((not (alexandria:proper-list-p raw-alist))
          (invalid field "Expected a proper alist inside (lisp-hash-table '...)." ))
         (t
          (let ((pairs (loop for entry in raw-alist
                             do (unless (and (consp entry) (stringp (car entry)))
                                  (invalid field "Expected (string . value) pair in lisp-hash-table, got ~S." entry))
                             collect (cons (car entry)
                                           (parse-lisp-quoted-json-datum (cdr entry) field)))))
            (lisp-hash-table pairs))))))
    ((and (consp arg) (sexp-sym-p (first arg) "LIST"))
     (let ((table (make-hash-table :test 'equal :size (max 1 (length (rest arg))))))
       (dolist (entry (rest arg) table)
         (unless (and (consp entry) (= (length entry) 3)
                      (sexp-sym-p (first entry) "CONS")
                      (stringp (second entry)))
           (invalid field "Expected (cons string value) inside (lisp-hash-table (list ...)), got ~S." entry))
         (setf (gethash (second entry) table)
               (parse-lisp-json-expr (third entry) field)))))
    (t (invalid field "Unsupported argument to lisp-hash-table: ~S." arg))))

(defun parse-lisp-json-expr (form field)
  "Safely parse an evaluated-position JSON expression from a Lisp snapshot."
  (cond
    ((or (stringp form) (realp form) (eq form t) (null form)) form)
    ((and (vectorp form) (not (stringp form)))
     (map 'vector (lambda (item) (parse-lisp-quoted-json-datum item field)) form))
    ((sexp-quote-p form)
     (parse-lisp-quoted-json-datum (second form) field))
    ((and (consp form) (sexp-sym-p (first form) "LISP-HASH-TABLE") (= (length form) 2))
     (parse-lisp-hash-table-form (second form) field))
    ((and (consp form) (sexp-sym-p (first form) "VECTOR"))
     (map 'vector (lambda (item) (parse-lisp-json-expr item field)) (rest form)))
    ((and (consp form) (sexp-sym-p (first form) "LIST"))
     (mapcar (lambda (item) (parse-lisp-json-expr item field)) (rest form)))
    (t (invalid field "Unsupported JSON expression in Lisp snapshot: ~S." form))))

(defun parse-lisp-keyword-value (form vocab field)
  (if (null form)
      nil
      (let ((name (sexp-kw-name form field)))
        (parse-vocab vocab (string-downcase name) :field field))))

(defun parse-lisp-object-ref (form field)
  (flet ((build-from-tag (tag rest-items quoted-p)
           (let ((tag-name (string-downcase (sexp-kw-name tag field))))
             (cond
               ((string= tag-name "entity")
                (unless (= (length rest-items) 1)
                  (invalid field "Malformed :entity object-ref: ~S." form))
                (make-entity-object (first rest-items)))
               ((string= tag-name "absent")
                (unless (null rest-items)
                  (invalid field "Malformed :absent object-ref: ~S." form))
                (make-absent-object))
               ((string= tag-name "literal")
                (unless (<= 1 (length rest-items) 2)
                  (invalid field "Malformed :literal object-ref: ~S." form))
                (let ((val (if quoted-p
                               (parse-lisp-quoted-json-datum (first rest-items) field)
                               (parse-lisp-json-expr (first rest-items) field)))
                      (dt (when (second rest-items)
                            (parse-lisp-keyword-value (second rest-items) 'literal-datatype field))))
                  (make-literal-object val dt)))
               (t (invalid field "Unknown object-ref tag ~S." tag))))))
    (cond
      ((sexp-quote-p form)
       (let ((inner (second form)))
         (unless (and (consp inner) (alexandria:proper-list-p inner))
           (invalid field "Quoted object-ref must be a proper list, got ~S." form))
         (build-from-tag (first inner) (rest inner) t)))
      ((and (consp form) (sexp-sym-p (first form) "LIST") (consp (rest form)))
       (build-from-tag (second form) (cddr form) nil))
      ((and (consp form) (sexp-sym-p (first form) "MAKE-ENTITY-OBJECT") (= (length form) 2))
       (make-entity-object (second form)))
      ((and (consp form) (sexp-sym-p (first form) "MAKE-ABSENT-OBJECT") (= (length form) 1))
       (make-absent-object))
      ((and (consp form) (sexp-sym-p (first form) "MAKE-LITERAL-OBJECT") (<= 2 (length form) 3))
       (make-literal-object (parse-lisp-json-expr (second form) field)
                            (when (third form)
                              (parse-lisp-keyword-value (third form) 'literal-datatype field))))
      (t (invalid field "Unsupported object-ref expression in Lisp snapshot: ~S." form)))))

(defun parse-lisp-scalar-value (kind form field)
  (cond
    ((consp kind)
     (parse-lisp-keyword-value form (second kind) field))
    ((eq kind :object-ref)
     (parse-lisp-object-ref form field))
    ((eq kind :json)
     (parse-lisp-json-expr form field))
    ((eq kind :boolean)
     (unless (or (eq form t) (null form))
       (invalid field "Expected T or NIL for boolean ~A, got ~S." field form))
     form)
    ((null form) nil)
    ((member kind '(:string :timestamp :cluster-id :slug :qid :uuid))
     (unless (stringp form)
       (invalid field "Expected string for ~A, got ~S." field form))
     form)
    ((eq kind :integer)
     (unless (integerp form)
       (invalid field "Expected integer for ~A, got ~S." field form))
     form)
    ((member kind '(:number :unit-interval))
     (unless (realp form)
       (invalid field "Expected number for ~A, got ~S." field form))
     form)
    (t (invalid field "Unsupported field kind ~S." kind))))

(defun parse-lisp-field-value (kind form field)
  (cond
    ((list-kind-p kind)
     (let ((elem-kind (second kind)))
       (cond
         ((null form) nil)
         ((sexp-quote-p form)
          (let ((items (second form)))
            (unless (alexandria:proper-list-p items)
              (invalid field "Expected a proper list for ~A, got ~S." field form))
            (mapcar (lambda (item) (parse-lisp-scalar-value elem-kind item field)) items)))
         ((and (consp form) (sexp-sym-p (first form) "LIST"))
          (mapcar (lambda (item) (parse-lisp-scalar-value elem-kind item field)) (rest form)))
         (t (invalid field "Expected a list for ~A, got ~S." field form)))))
    ((eq kind :weights)
     (cond
       ((null form) nil)
       ((sexp-quote-p form)
        (let ((pairs (second form)))
          (unless (alexandria:proper-list-p pairs)
            (invalid field "Expected a weights alist for ~A, got ~S." field form))
          (loop for pair in pairs
                do (unless (and (consp pair) (stringp (car pair))
                                (or (null (cdr pair)) (realp (cdr pair))))
                     (invalid field "Invalid weight pair ~S in ~A." pair field))
                collect (cons (car pair) (cdr pair)))))
       ((and (consp form) (sexp-sym-p (first form) "LIST"))
        (loop for entry in (rest form)
              do (unless (and (consp entry) (= (length entry) 3)
                              (sexp-sym-p (first entry) "CONS")
                              (stringp (second entry))
                              (or (null (third entry)) (realp (third entry))))
                   (invalid field "Invalid weight entry ~S in ~A." entry field))
              collect (cons (second entry) (third entry))))
       (t (invalid field "Expected weights alist for ~A, got ~S." field form))))
    (t (parse-lisp-scalar-value kind form field))))

(defun match-allowed-class (form expected-classes field)
  (unless (and (sexp-quote-p form)
               (consp (second form))
               (eq (first (second form)) :sym))
    (invalid field "Expected quoted class name in make-instance, got ~S." form))
  (let* ((raw-name (second (second form)))
         (cls (find raw-name expected-classes :key #'symbol-name :test #'string-equal)))
    (unless cls
      (invalid field "Class ~S is not allowed here (expected one of ~{~(~A~)~^, ~})."
               raw-name expected-classes))
    cls))

(defun parse-lisp-record-initargs (spec plist-forms &key extra-allowed)
  (unless (evenp (length plist-forms))
    (invalid (record-spec-wire-name spec) "Odd number of initarg forms in ~A record."
             (record-spec-wire-name spec)))
  (let ((fields (record-spec-fields spec))
        (seen (make-hash-table :test 'eq))
        (initargs '()))
    (loop for (kform vform) on plist-forms by #'cddr
          for kname = (sexp-kw-name kform (record-spec-wire-name spec))
          for field = (find kname fields
                            :key (lambda (f) (symbol-name (field-slot f)))
                            :test #'string-equal)
          do (cond
               (field
                (let ((slot (field-slot field)))
                  (when (gethash slot seen)
                    (invalid (field-wire-key field) "Duplicate initarg :~(~A~) in ~A."
                             slot (record-spec-wire-name spec)))
                  (setf (gethash slot seen) t)
                  (push (alexandria:make-keyword slot) initargs)
                  (push (parse-lisp-field-value (field-kind field) vform (field-wire-key field))
                        initargs)))
               ((and extra-allowed (member kname extra-allowed :test #'string-equal))
                nil)
               (t
                (invalid (string-downcase kname) "~A has no slot :~(~A~)."
                         (record-spec-wire-name spec) kname))))
    (nreverse initargs)))

(defun parse-lisp-record-form (form expected-classes field)
  "Safely instantiate a Cartulary record from a (make-instance 'class ...) S-expression."
  (unless (and (consp form) (alexandria:proper-list-p form))
    (invalid field "Expected a record constructor form, got ~S." form))
  (cond
    ((sexp-sym-p (first form) "MAKE-INSTANCE")
     (unless (>= (length form) 2)
       (invalid field "Malformed make-instance form: ~S." form))
     (let* ((class-sym (match-allowed-class (second form) expected-classes field))
            (spec (record-spec-named (if (member class-sym *lisp-cluster-classes*)
                                         'cluster
                                         class-sym)))
            (initargs (parse-lisp-record-initargs spec (cddr form))))
       (apply #'make-instance class-sym initargs)))
    ((and (sexp-sym-p (first form) "MAKE-CLUSTER-INSTANCE")
          (equal expected-classes *lisp-cluster-classes*))
     (let ((plist (rest form))
           (layer-kind nil))
       (unless (evenp (length plist))
         (invalid "cluster" "Odd number of initargs in make-cluster-instance."))
       (loop for (kform vform) on plist by #'cddr
             when (string-equal (sexp-kw-name kform "cluster") "LAYER-KIND")
               do (setf layer-kind (parse-lisp-keyword-value vform 'layer-kind "layer_kind")))
       (unless layer-kind
         (invalid "layer_kind" "make-cluster-instance requires :layer-kind."))
       (apply #'make-cluster-instance
              :layer-kind layer-kind
              (parse-lisp-record-initargs (record-spec-named 'cluster) plist
                                          :extra-allowed '("LAYER-KIND")))))
    ((and (sexp-sym-p (first form) "MAKE-ENTITY")
          (equal expected-classes '(entity)))
     (apply #'make-entity (parse-lisp-record-initargs (record-spec-named 'entity) (rest form))))
    (t (invalid field "Expected (make-instance ...) form for ~A, got ~S." field form))))

(defun parse-lisp-record-list (form class-name field)
  (cond
    ((null form) nil)
    ((and (sexp-quote-p form) (null (second form))) nil)
    ((and (consp form) (sexp-sym-p (first form) "LIST"))
     (mapcar (lambda (item) (parse-lisp-record-form item (list class-name) field))
             (rest form)))
    (t (invalid field "Expected (list ...) or NIL for :~A, got ~S." field form))))

(defun valid-in-package-form-p (form)
  (and (consp form)
       (= (length form) 2)
       (sexp-sym-p (first form) "IN-PACKAGE")
       (let ((pkg (second form)))
         (or (and (stringp pkg) (string-equal pkg "CARTULARY.CORE"))
             (and (consp pkg) (eq (first pkg) :kw) (string-equal (second pkg) "CARTULARY.CORE"))
             (and (consp pkg) (eq (first pkg) :sym)
                  (let ((s (second pkg)))
                    (or (string-equal s "CARTULARY.CORE")
                        (string-equal s "#:CARTULARY.CORE"))))))))

(defun lisp->snapshot (source)
  "Safely parse a Common Lisp snapshot produced by SNAPSHOT->LISP (string or stream)
into a real CLUSTER-SNAPSHOT without invoking CL:READ or CL:EVAL."
  (let ((forms (read-sexp-forms source)))
    (when (and forms (valid-in-package-form-p (first forms)))
      (setf forms (rest forms)))
    (unless (= (length forms) 1)
      (invalid "data" "Lisp snapshot must contain exactly one make-cluster-snapshot form (found ~D)."
               (length forms)))
    (let ((form (first forms)))
      (unless (and (consp form) (alexandria:proper-list-p form)
                   (sexp-sym-p (first form) "MAKE-CLUSTER-SNAPSHOT"))
        (invalid "data" "Expected top-level (make-cluster-snapshot ...) form, got ~S." form))
      (let ((plist (rest form))
            (seen (make-hash-table :test 'eq))
            (cluster nil)
            (slot-initargs '()))
        (unless (evenp (length plist))
          (invalid "data" "Odd number of keyword arguments in make-cluster-snapshot."))
        (loop for (kform vform) on plist by #'cddr
              for kname = (sexp-kw-name kform "data")
              do (cond
                   ((string-equal kname "CLUSTER")
                    (when (gethash 'cluster seen)
                      (invalid "cluster" "Duplicate :cluster key in make-cluster-snapshot."))
                    (setf (gethash 'cluster seen) t
                          cluster (parse-lisp-record-form vform *lisp-cluster-classes* "cluster")))
                   (t
                    (let ((entry (find kname +snapshot-record-slots+
                                       :key (lambda (pair) (symbol-name (cdr pair)))
                                       :test #'string-equal)))
                      (unless entry
                        (invalid (string-downcase kname)
                                 "Unknown make-cluster-snapshot keyword :~(~A~)." kname))
                      (let ((class-name (car entry))
                            (slot (cdr entry)))
                        (when (gethash slot seen)
                          (invalid (string-downcase kname)
                                   "Duplicate :~(~A~) key in make-cluster-snapshot." slot))
                        (setf (gethash slot seen) t)
                        (push (alexandria:make-keyword slot) slot-initargs)
                        (push (parse-lisp-record-list vform class-name (string-downcase (symbol-name slot)))
                              slot-initargs))))))
        (unless cluster
          (invalid "cluster" "Lisp snapshot is missing required :cluster record."))
        (apply #'make-cluster-snapshot :cluster cluster (nreverse slot-initargs))))))
