(in-package #:cartulary.core)

;;; Shared S-expression parser, Lisp literal formatters, literal classification,
;;; and canonical fact ordering used across TriG, Statice, and Joshua exporters/importers.

(defun lisp-string-literal (text encoding)
  "Format TEXT as a Lisp double-quoted string literal encoded with ENCODING (stripping controls)."
  (let ((s (encode-export-string (or text "") encoding :strip-controls t)))
    (with-output-to-string (out)
      (write-char #\" out)
      (loop for c across s
            do (when (or (char= c #\\) (char= c #\"))
                 (write-char #\\ out))
               (write-char c out))
      (write-char #\" out))))

(defun lisp-single-float-literal (val)
  "Format VAL as an explicit single-float Lisp literal (with 'f' exponent marker)."
  (let* ((f (coerce val 'single-float))
         (*read-default-float-format* 'double-float)
         (s (format nil "~S" f)))
    ;; SBCL prints single-floats with 'f' exponent when *read-default-float-format* is double-float.
    (cond ((or (find #\f s) (find #\F s)) s)
          ((find #\. s) (concatenate 'string s "f0"))
          (t (concatenate 'string s ".0f0")))))

(defun classify-literal-object (object)
  "Classify a literal OBJECT-REF into (values effective-kind value explicit-datatype).
EFFECTIVE-KIND is one of :integer, :decimal, :boolean, :string, :date, or :json."
  (let ((val (object-literal-value object))
        (dt (object-literal-datatype object)))
    (values (cond ((or (eq dt :integer) (and (null dt) (integerp val))) :integer)
                  ((or (eq dt :decimal) (and (null dt) (realp val) (not (integerp val)))) :decimal)
                  ((or (eq dt :boolean) (and (null dt) (or (eq val t) (null val)))) :boolean)
                  ((or (eq dt :string) (and (null dt) (stringp val))) :string)
                  (dt dt)
                  (t :json))
            val dt)))

(defun sort-facts-canonically (facts &key (subject-key #'fact-subject))
  "Return a fresh list of FACTS sorted deterministically by (subject-key, predicate, fact-id)."
  (stable-sort (copy-list facts)
               (lambda (a b)
                 (let ((sa (funcall subject-key a))
                       (sb (funcall subject-key b)))
                   (or (string< sa sb)
                       (and (string= sa sb)
                            (or (string< (fact-predicate a) (fact-predicate b))
                                (and (string= (fact-predicate a) (fact-predicate b))
                                     (string< (fact-id a) (fact-id b))))))))))

;;; Safe S-expression parser (for Statice logical dumps and Joshua derivation records).
;;; Does not invoke CL:READ, so it is immune to reader macros (#.) and missing packages (SCL, LISP, STATICE-MODEL).

(defun sexp-delimiter-p (c)
  (or (null c) (member c '(#\Space #\Tab #\Newline #\Return #\Page #\( #\) #\" #\; #\'))))

(defun sexp-parse-number (token)
  "Parse integer, rational, or float token (including Lisp f/d/s/l/e exponent markers).
Returns (values number ok-p)."
  (when (and (plusp (length token))
             (or (digit-char-p (char token 0))
                 (and (> (length token) 1)
                      (member (char token 0) '(#\+ #\- #\.)))))
    ;; Try integer first
    (multiple-value-bind (int pos) (parse-integer token :junk-allowed t)
      (when (and int (= pos (length token)))
        (return-from sexp-parse-number (values int t))))
    ;; Try rational (e.g. 1/2, -3/4)
    (let ((slash (position #\/ token)))
      (when (and slash (plusp slash) (< (1+ slash) (length token))
                 (not (position #\/ token :start (1+ slash))))
        (multiple-value-bind (num npos) (parse-integer token :end slash :junk-allowed t)
          (when (and num (= npos slash))
            (let ((denom-str (subseq token (1+ slash))))
              (when (and (plusp (length denom-str)) (every #'digit-char-p denom-str))
                (let ((denom (parse-integer denom-str)))
                  (unless (zerop denom)
                    (return-from sexp-parse-number (values (/ num denom) t))))))))))
    ;; Try float (normalize Lisp exponent markers f/F/d/D/s/S/l/L -> e)
    (let* ((norm (with-output-to-string (out)
                   (loop for c across token
                         do (write-char (if (member c '(#\f #\F #\d #\D #\s #\S #\l #\L)) #\e c) out))))
           (has-float-cue (or (find #\. norm) (find #\e norm) (find #\E norm))))
      (when (and has-float-cue
                 (ppcre:scan "^[+-]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$" norm))
        (let ((*read-eval* nil)
              (*read-default-float-format* 'double-float))
          (handler-case
              (multiple-value-bind (num pos) (read-from-string norm)
                (when (and (realp num) (= pos (length norm)))
                  (values num t)))
            (error () (values nil nil))))))))

(defparameter *sexp-known-keywords*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (kw '(:entity :relation-data :version :schema :area :areas :name :domains :types
                  :attributes :unique :index :inverse :no-nulls :read-only :set-of :single-valued
                  :statice-null :derived :subject :predicate :object :rule :rule-name
                  :antecedents :out-antecedents :confidence :source-ref :literal :absent
                  :string :integer :decimal :boolean :date :json
                  :manifest :cluster :entities :active-facts :retracted-filtered :ref
                  :tms :ltms :default :retracted-ids :e :r :s :i :f :b :a))
      (setf (gethash (symbol-name kw) table) kw))
    table)
  "Closed allowlist of keywords recognized by SEXP-PARSE-ATOM without interning untrusted tokens.")

(defun sexp-parse-atom (token)
  (let ((upper (string-upcase token)))
    (cond ((string= upper "T") t)
          ((string= upper "NIL") nil)
          ((string= upper "STATICE-MODEL::THE-NULL-VALUE") :statice-null)
          ((and (> (length token) 1) (char= (char token 0) #\:))
           (let ((name (subseq token 1)))
             (or (gethash (string-upcase name) *sexp-known-keywords*)
                 (list :kw name))))
          (t (multiple-value-bind (num ok) (sexp-parse-number token)
               (if ok num (list :sym token)))))))

(defun read-sexp-forms (source)
  "Safely read all top-level S-expression forms from string or stream SOURCE.
Strings -> string, integers/floats -> number, T -> T, NIL -> NIL, :kw -> keyword,
STATICE-MODEL::THE-NULL-VALUE -> :STATICE-NULL, other symbols -> (:SYM raw-name), lists -> CL list."
  (if (stringp source)
      (with-input-from-string (in source) (read-sexp-forms in))
      (labels ((skip-ws ()
                 (loop for c = (peek-char nil source nil nil)
                       while c
                       do (cond ((member c '(#\Space #\Tab #\Newline #\Return #\Page))
                                 (read-char source))
                                ((char= c #\;)
                                 (loop for ch = (read-char source nil nil)
                                       while (and ch (not (char= ch #\Newline)))))
                                (t (return c)))))
               (read-string-lit ()
                 (read-char source) ; consume opening quote
                 (with-output-to-string (out)
                   (loop for c = (read-char source nil nil)
                         do (cond ((null c)
                                   (invalid "data" "Unterminated string literal in S-expression input."))
                                  ((char= c #\\)
                                   (let ((next (read-char source nil nil)))
                                     (unless next
                                       (invalid "data" "Unterminated escape in string literal."))
                                     (write-char next out)))
                                  ((char= c #\") (return))
                                  (t (write-char c out))))))
               (read-token ()
                 (with-output-to-string (out)
                   (loop for c = (peek-char nil source nil nil)
                         until (sexp-delimiter-p c)
                         do (write-char (read-char source) out))))
               (read-form ()
                 (let ((c (skip-ws)))
                   (cond ((null c) (values nil nil))
                         ((char= c #\))
                          (invalid "data" "Unexpected ')' in S-expression input."))
                         ((char= c #\')
                          (read-char source)
                          (multiple-value-bind (inner ok) (read-form)
                            (unless ok
                              (invalid "data" "Unexpected EOF after quote in S-expression input."))
                            (values (list (list :sym "QUOTE") inner) t)))
                         ((char= c #\#)
                          (read-char source)
                          (let ((next (peek-char nil source nil nil)))
                            (cond
                              ((null next)
                               (invalid "data" "Unexpected EOF after '#' in S-expression input."))
                              ((char= next #\.)
                               (invalid "data" "Read-time evaluation (#.) is not permitted in S-expression input."))
                              ((char= next #\()
                               (multiple-value-bind (lst ok) (read-form)
                                 (unless ok
                                   (invalid "data" "Unexpected EOF inside vector literal."))
                                 (unless (alexandria:proper-list-p lst)
                                   (invalid "data" "Dotted list is not allowed inside vector literal."))
                                 (values (coerce lst 'vector) t)))
                              ((char= next #\:)
                               (read-char source)
                               (let ((tok (read-token)))
                                 (when (zerop (length tok))
                                   (invalid "data" "Empty uninterned symbol '#:' in S-expression input."))
                                 (values (list :sym (concatenate 'string "#:" tok)) t)))
                              (t
                               (let ((tok (read-token)))
                                 (values (list :sym (concatenate 'string "#" tok)) t))))))
                         ((char= c #\")
                          (values (read-string-lit) t))
                         ((char= c #\()
                          (read-char source)
                          (let ((items '())
                                (dotted nil)
                                (tail nil))
                            (loop
                              (let ((nc (skip-ws)))
                                (cond ((null nc)
                                       (invalid "data" "Unterminated '(' in S-expression input."))
                                      ((char= nc #\))
                                       (read-char source)
                                       (return (values (if dotted
                                                           (nconc (nreverse items) tail)
                                                           (nreverse items))
                                                       t)))
                                      (dotted
                                       (invalid "data" "Expected ')' after dotted pair tail in S-expression input."))
                                      (t (multiple-value-bind (item ok) (read-form)
                                           (unless ok
                                             (invalid "data" "Unexpected EOF inside list."))
                                           (if (and (consp item) (eq (first item) :sym) (string= (second item) "."))
                                               (progn
                                                 (when (null items)
                                                   (invalid "data" "Unexpected '.' at start of list in S-expression input."))
                                                 (multiple-value-bind (cdr-item cdr-ok) (read-form)
                                                   (unless cdr-ok
                                                     (invalid "data" "Unexpected EOF after '.' in S-expression input."))
                                                   (setf dotted t
                                                         tail cdr-item)))
                                               (push item items)))))))))
                         (t
                          (let ((tok (read-token)))
                            (values (sexp-parse-atom tok) t)))))))
        (loop with forms = '()
              do (multiple-value-bind (form ok) (read-form)
                   (unless ok (return (nreverse forms)))
                   (push form forms))))))
