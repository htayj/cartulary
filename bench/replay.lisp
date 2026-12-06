(in-package #:cartulary.bench)

(defun session-caller (target)
  (etypecase target
    (function target)
    (string (gateway-client target))
    (engine:knowledge-base
     (let ((registry (benchmark-registry)))
       (lambda (mode name args actor)
         (handler-case
             (let ((mode (parse-vocab 'tool-mode mode)))
               (multiple-value-bind (handler tool) (gw:lookup-handler name mode registry)
                 (unless tool (invalid "name" "Unknown tool ~S in mode ~A." name mode))
                 (gw::validate-arguments (gw::tool-input-schema tool mode) args)
                 (when (and (gw::write-tool-p name)
                            (or (null actor) (zerop (length (string-trim '(#\Space #\Tab) actor)))))
                   (invalid "X-Cartulary-Agent" "Write tools require an agent identity."))
                 (unless handler (error 'backend-error :backend "gateway" :cause name :message "Tool handler unavailable."))
                 (let ((result (funcall handler target args mode actor)))
                   (values (if (hash-table-p result) result (result->json result)) 200))))
           (cartulary-error (e) (values (json-object "error" (wire-form e)) (condition-rest-status e)))))))))

(defun record-call (stream caller mode tool args &key (actor "bakeoff"))
  "Invoke CALLER and append one complete JSONL entry to STREAM. Return its body and HTTP status.
CALLER can be a base URL, a knowledge base, or a function of (mode tool arguments actor)."
  (multiple-value-bind (body status) (funcall (session-caller caller) mode tool args actor)
    (write-line (json-string (json-object "mode" mode "tool" tool "actor" actor "arguments" args
                                          "status" (or status 200) "result" body)) stream)
    (finish-output stream)
    (values body (or status 200))))

(defun id-field-p (key)
  (or (member key '("id" "last_commit" "retracted" "cascaded" "antecedents" "referenced_by"
                    "supersedes" "retraction_cause") :test #'equal)
      (alexandria:ends-with-subseq "_id" key)
      (alexandria:ends-with-subseq "_ids" key)))

(defun timestamp-field-p (key)
  (or (alexandria:ends-with-subseq "_at" key) (equal key "next_since")))

(defun translate-arguments (value bindings &optional (field ""))
  (typecase value
    (string (if (or (id-field-p field) (equal field "since") (timestamp-field-p field))
                (gethash value bindings value) value))
    (hash-table
     (let ((out (json-object)))
       (maphash (lambda (key v)
                  (setf (gethash key out) (if (equal key "literal") v (translate-arguments v bindings key))))
                value)
       out))
    (vector (map 'vector (lambda (v) (translate-arguments v bindings field)) value))
    (t value)))

(defun compare-reply (expected actual bindings reverse-ids line)
  (labels ((differ-at (path)
             (error "Session line ~D differs at ~A." line path))
           (walk (old new field path literal)
             (cond
               ((hash-table-p old)
                (unless (and (hash-table-p new) (= (hash-table-count old) (hash-table-count new))) (differ-at path))
                (maphash (lambda (key value)
                           (let ((child (format nil "~A.~A" path key)))
                             (unless (nth-value 1 (gethash key new)) (differ-at child))
                             (walk value (gethash key new) key child (or literal (equal key "literal"))))) old))
               ((and (vectorp old) (not (stringp old)))
                (unless (and (vectorp new) (not (stringp new)) (= (length old) (length new))) (differ-at path))
                (loop for a across old for b across new for i from 0
                      do (walk a b field (format nil "~A[~D]" path i) literal)))
               ((and (not literal) (id-field-p field) (uuid-v7-p old) (uuid-v7-p new))
                ;; Preserve reference identity both within a result and across later calls.
                (unless (and (equal new (gethash old bindings new)) (equal old (gethash new reverse-ids old)))
                  (differ-at path))
                (setf (gethash old bindings) new (gethash new reverse-ids) old))
               ((and (not literal) (timestamp-field-p field)
                     (stringp old) (stringp new)
                     (ppcre:scan "^\\d{4}-\\d{2}-\\d{2}T" old) (ppcre:scan "^\\d{4}-\\d{2}-\\d{2}T" new))
                (setf (gethash old bindings) new))
               ((and (realp old) (realp new)) (unless (= old new) (differ-at path)))
               ((not (equal old new)) (differ-at path)))))
    (walk expected actual "" "result" nil)))

(defun replay-session (file target &key resolver-varies)
  "Return matched call count, final reply, and count of differing advisory lists.
RESOLVER-VARIES permits different possible_duplicates rankings on recorded writes."
  (let ((caller (session-caller target))
        (bindings (make-hash-table :test 'equal)) (reverse-ids (make-hash-table :test 'equal))
        (last-body nil) (advisory-differences 0))
    (with-open-file (in file :external-format :utf-8)
      (loop for text = (read-line in nil) while text for line from 1
            for row = (parse-json text)
            do (multiple-value-bind (body status)
                   (funcall caller (gethash "mode" row) (gethash "tool" row)
                            (translate-arguments (gethash "arguments" row) bindings) (gethash "actor" row))
                 (unless (= (or status 200) (gethash "status" row 200))
                   (error "Session line ~D HTTP status differs, received ~A." line status))
                 (setf last-body body)
                 (let ((expected (gethash "result" row)))
                   ;; Advisory rankings depend on the configured resolver. Require
                   ;; the field on both sides and compare all other fields normally.
                   (when (and resolver-varies (member (gethash "tool" row) '("tell" "catalog_entity") :test #'equal))
                     (let ((old (gethash "possible_duplicates" expected)) (new (gethash "possible_duplicates" body)))
                       (assert (and (typep old '(vector t)) (typep new '(vector t))))
                       (unless (equal (json-string old) (json-string new)) (incf advisory-differences))
                       (setf (gethash "possible_duplicates" expected) new)))
                   (compare-reply expected body bindings reverse-ids line)))
            count t into matched
            finally (return (values matched last-body advisory-differences))))))
