(in-package #:cartulary.core)

(defparameter +meta+ "urn:cartulary:meta")

(defparameter +rdf+ "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

(defparameter +xsd+ "http://www.w3.org/2001/XMLSchema#")

(defun cat (&rest parts) (apply #'concatenate 'string parts))

(defun cy (name) (cat "urn:cartulary:v:" name))

(defun rdf (name) (cat +rdf+ name))

(defun xsd (name) (cat +xsd+ name))

(defun entity-iri (qid) (cat "urn:cartulary:e:" qid))

(defun predicate-iri (slug) (cat "urn:cartulary:p:" slug))

(defun cluster-iri (id) (cat "urn:cartulary:cluster:" (check-cluster-id id)))

(defun work-graph (id) (cat "urn:cluster-work:" id))

(defun prov-graph (id) (cat "urn:cluster-prov:" id))

(defun vec-graph (id) (cat "urn:cluster-vec:" id))

(defun main-graph (cluster)
  (cat "urn:cluster:" (vocab-string (cluster-layer-kind cluster)) ":" (cluster-id cluster)))

(defun literal (lex &optional datatype language)
  (list :literal lex datatype language))

;; Terms are IRIs (strings), (:blank label), (:literal lexical datatype lang),
;; or (:triple subject predicate object). A directional tag includes "--ltr/rtl".
(defun pn-base-p (c)
  (and c (let ((n (char-code c)))
           (or (<= 65 n 90) (<= 97 n 122) (<= #xc0 n #xd6) (<= #xd8 n #xf6)
               (<= #xf8 n #x2ff) (<= #x370 n #x37d) (<= #x37f n #x1fff)
               (<= #x200c n #x200d) (<= #x2070 n #x218f) (<= #x2c00 n #x2fef)
               (<= #x3001 n #xd7ff) (<= #xf900 n #xfdcf) (<= #xfdf0 n #xfffd)
               (<= #x10000 n #xeffff)))))

(defun blank-char-p (c &optional first)
  (and c (or (pn-base-p c) (char= c #\_) (char<= #\0 c #\9)
             (and (not first)
                  (or (find c "-.") (= (char-code c) #xb7)
                      (<= #x300 (char-code c) #x36f) (<= #x203f (char-code c) #x2040))))))

(defvar *rdf-escape-non-ascii* nil
  "When true, WRITE-RDF-STRING escapes characters with code > #x7E using Turtle \\uXXXX / \\UXXXXXXXX.")

(defun write-rdf-string (value stream iri-p)
  (write-char (if iri-p #\< #\") stream)
  (loop for c across value
        for code = (char-code c)
        do (cond ((or (< code 32)
                      (and *rdf-escape-non-ascii* (> code #x7E))
                      (and iri-p (or (char= c #\Space) (find c "<>\"{}|^\\`"))))
                  (if (<= code #xFFFF)
                      (format stream "\\u~4,'0X" code)
                      (format stream "\\U~8,'0X" code)))
                 ((and (not iri-p) (find c "\\\"")) (write-char #\\ stream) (write-char c stream))
                 (t (write-char c stream))))
  (write-char (if iri-p #\> #\") stream))

(defparameter +simple-local+ (ppcre:create-scanner "^[A-Za-z0-9_](?:[A-Za-z0-9_.-]*[A-Za-z0-9_-])?$"))

(defun write-term (term stream &optional prefix namespace)
  (cond ((stringp term)
         (let ((local (and namespace (alexandria:starts-with-subseq namespace term)
                           (subseq term (length namespace)))))
           (if (and local (ppcre:scan +simple-local+ local))
               (format stream "~A:~A" prefix local)
               (write-rdf-string term stream t))))
        (t (ecase (first term)
             (:blank (format stream "_:~A" (second term)))
             (:literal
              (write-rdf-string (second term) stream nil)
              (cond ((fourth term) (format stream "@~A" (fourth term)))
                    ((third term) (write-string "^^" stream) (write-term (third term) stream))))
             (:triple
              (write-string "<<( " stream)
              (dolist (part (rest term)) (write-term part stream prefix namespace) (write-char #\Space stream))
              (write-string ")>>" stream))))))

(defun term-text (term)
  (with-output-to-string (out) (write-term term out)))

(defun write-spo (spo out &optional prefix namespace)
  (dolist (term spo)
    (write-term term out prefix namespace)
    (write-char #\Space out))
  (write-line "." out))

(defun camel-name (name)
  (with-output-to-string (out)
    (loop with upper = nil for c across name
          do (cond ((find c "_-") (setf upper t))
                   (upper (write-char (char-upcase c) out) (setf upper nil))
                   (t (write-char c out))))))

(defun class-iri (class)
  (let ((name (camel-name (record-spec-wire-name (record-spec-named class)))))
    (cy (string-capitalize name :end 1))))

(defun resource (record id)
  (typecase record
    (cluster (cluster-iri id))
    (entity (entity-iri (entity-qid record)))
    (fact (cat "fact:" (fact-id record)))
    (justification (cat "just:" (justification-id record)))
    (event (cat "ev:" (event-id record)))
    (source-anchor (cat "anchor:" (source-anchor-id record)))
    (competency-question (cat "urn:cartulary:cq:" (quri:url-encode (competency-question-cq-code record))))
    (t (cat "urn:cartulary:" (record-wire-name record) ":"
            (quri:url-encode (record-sort-key record))))))

(defun record-graph (record cluster)
  (typecase record
    ((or cluster competency-question) +meta+)
    (entity (main-graph cluster))
    ((or fact justification event) (prov-graph (cluster-id cluster)))
    (t (work-graph (cluster-id cluster)))))

(defun field-predicate (class field)
  (let ((key (field-wire-key field)))
    (cond ((and (eq class 'entity) (string= key "canonical_name")) "http://www.w3.org/2000/01/rdf-schema#label")
          ((and (eq class 'entity) (string= key "aliases")) "http://www.w3.org/2004/02/skos/core#altLabel")
          ((and (eq class 'entity) (string= key "type")) (rdf "type"))
          (t (cy (or (cdr (assoc key '(("source_ref" . "source") ("anchor_ids" . "anchor")
                                        ("is_stub" . "stub")) :test #'equal))
                     (camel-name key)))))))

(defun special-field-p (class key)
  (and (eq class 'fact) (member key '("subject" "predicate" "object") :test #'equal)))

(defun encode-scalar-term (kind value pred id)
  (cond ((equal pred (rdf "type")) (cat "urn:cartulary:t:" id "#" value))
        ((eq kind :qid) (entity-iri value))
        ((equal pred (cy "anchor")) (cat "anchor:" value))
        ((equal pred (cy "factId")) (cat "fact:" value))
        ((eq kind :integer) (literal (princ-to-string value) (xsd "integer")))
        ((eq kind :boolean) (literal (if value "true" "false") (xsd "boolean")))
        ((member kind '(:json :weights)) (literal (json-string value) (cy "json")))
        ((member kind '(:unit-interval :number))
         (literal (json-string value) (xsd (if (integerp value) "integer" "double"))))
        (t (literal value))))

(defun object-term (ref)
  (cond ((entity-object-p ref)
         (entity-iri (object-qid ref)))
        ((absent-object-p ref)
         (cy "absent"))
        (t
         (let ((val (object-literal-value ref)) (type (object-literal-datatype ref)))
           (literal (if (and (stringp val) (not (eq type :json))) val (json-string val))
                    (case type
                      (:json (cy "json"))
                      ((:integer :decimal :boolean :date) (xsd (vocab-string type)))
                      (t (unless (stringp val) (cy "json")))))))))

(defun fact-spo (fact)
  (list (entity-iri (fact-subject fact)) (predicate-iri (fact-predicate fact))
        (object-term (fact-object fact))))

(defun record-quads (record cluster)
  (let* ((id (and cluster (cluster-id cluster))) (g (record-graph record cluster))
         (s (resource record id)) (spec (record-spec-for record)) (class (record-spec-name spec))
         (quads nil))
    (flet ((emit (p o &optional (graph g)) (push (list graph s p o) quads)))
      ;; cy:metaKind identifies entity descriptions even for untyped stubs.
      (unless (eq class 'entity) (emit (rdf "type") (class-iri class)))
      (when (eq class 'cluster) (emit (cy "layerKind") (literal (vocab-string (cluster-layer-kind record)))))
      (dolist (field (record-spec-fields spec))
        (let* ((key (field-wire-key field)) (kind (field-kind field))
               (value (slot-value record (field-slot field)))
               (pred (field-predicate class field)))
          (unless (or (special-field-p class key)
                      (and (eq class 'entity) (member key '("qid" "slug" "cluster") :test #'equal)))
            (let ((wire (encode-field-value kind value)))
              (cond ((and (consp kind) (eq :list (first kind)))
                     (loop for item across wire do (emit pred (encode-scalar-term (second kind) item pred id)))
                     ;; RDF properties are sets. Preserve array order and duplicates for exact restore.
                     (when (> (length wire) 1)
                       (emit (cy (cat "order-" key)) (literal (json-string wire) (cy "json"))
                             (if (eq class 'entity) (work-graph id) g))))
                    ((not (json-null-p wire)) (emit pred (encode-scalar-term kind wire pred id))))))))
      (when (eq class 'fact)
        (let ((spo (fact-spo record)))
          (emit (rdf "reifies") (cons :triple spo))
          ;; RDF canonicalization can merge distinct wire literals (e.g. explicit
          ;; :string vs unspecified, decimal lexical forms, JSON false vs null).
          (when (literal-object-p (fact-object record))
            (emit (cy "objectForm") (literal (json-string (encode-field-value :object-ref (fact-object record)))
                                             (cy "json"))))
          (when (member (fact-status record) '(:active :disputed))
            (push (cons (main-graph cluster) spo) quads)))))
    quads))

(defun quad-set (records cluster)
  (let ((table (make-hash-table :test 'equal)))
    (dolist (record records table)
      (dolist (quad (record-quads record cluster))
        (setf (gethash quad table) t)))))

(defun spo-less-p (a b)
  (loop for x in a for y in b
        for left = (term-text x) for right = (term-text y)
        unless (string= left right) return (string< left right)))

(defun turtle-prefix-p (name)
  (and (stringp name) (plusp (length name)) (pn-base-p (char name 0))
       (not (eql #\. (char name (1- (length name))))) (every #'blank-char-p name)))

(defun snapshot->trig (snapshot stream
                       &key (include-justifications t include-justifications-p)
                            status encoding subgraph (hops 0) (closed t)
                            since-revision dedup-anchors justifications)
  "Write main, provenance, workflow, then this cluster's restore metadata."
  (multiple-value-bind (prepared meta)
      (apply #'prepare-export-snapshot snapshot
             :status status :encoding encoding
             :subgraph subgraph :hops hops :closed closed
             :since-revision since-revision
             :dedup-anchors dedup-anchors :justifications justifications
             :default-status :all :default-encoding :utf8 :default-dedup-anchors :inline
             (when include-justifications-p
               (list :include-justifications include-justifications)))
    (let* ((*rdf-escape-non-ascii* (eq (getf meta :encoding) :ascii-json-escape))
           (cluster (snapshot-cluster prepared)) (id (cluster-id cluster))
           (ns (cat (entity-iri id) "#"))
           (requested (cluster-prefix cluster))
           (prefix (if (turtle-prefix-p requested) requested "e"))
           (quads (alexandria:hash-table-keys
                   (quad-set (cons cluster (snapshot-records prepared :include-justifications t))
                             cluster))))
      (format stream "@prefix ~A: <~A> .~%~%" prefix ns)
      (dolist (graph (list (main-graph cluster) (prov-graph id) (work-graph id) +meta+))
        (let ((triples (loop for (g . spo) in quads when (equal g graph) collect spo)))
          (when triples
            (format stream "<~A> {~%" graph)
            (dolist (spo (sort triples #'spo-less-p))
              (write-string "  " stream)
              (write-spo spo stream prefix ns))
            (write-line "}" stream))))))
  snapshot)

(defmethod write-snapshot ((format (eql :trig)) snapshot stream
                           &key (include-justifications t include-justifications-p)
                                status encoding subgraph (hops 0) (closed t)
                                since-revision dedup-anchors justifications
                                profile mode tms)
  (declare (ignore profile mode tms))
  (apply #'snapshot->trig snapshot stream
         :status status :encoding encoding
         :subgraph subgraph :hops hops :closed closed
         :since-revision since-revision
         :dedup-anchors dedup-anchors :justifications justifications
         (when include-justifications-p
           (list :include-justifications include-justifications))))
