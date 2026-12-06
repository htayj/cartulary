(in-package #:cartulary.lexical)

(defconstant +default-lexical-threshold+ 0.51d0)

(defclass lexical-resolver (entity-resolver)
  ((threshold :initarg :threshold :initform +default-lexical-threshold+
              :reader lexical-resolver-threshold)
   (indexes :initform (make-hash-table :test 'equal) :reader lexical-indexes)
   (lock :initform (sb-thread:make-mutex :name "Cartulary lexical indexes")
         :reader lexical-index-lock)))

(defmethod initialize-instance :after ((resolver lexical-resolver) &key)
  (let ((threshold (lexical-resolver-threshold resolver)))
    (unless (typep threshold '(real 0 1))
      (invalid "threshold" "Expected a number between 0 and 1, got ~S." threshold))))

(defun make-lexical-resolver (&key (threshold +default-lexical-threshold+))
  "Rank positive lexical matches at or above THRESHOLD."
  (make-instance 'lexical-resolver :threshold threshold))

(defstruct lexical-entry qid type-slug terms)

(defun lexical-entry-for (entity)
  (let ((type-slug (entity-type-slug entity)))
    (make-lexical-entry
     :qid (copy-seq (entity-qid entity))
     :type-slug (when type-slug (copy-seq type-slug))
     :terms (remove nil (list* (prepare-lexical-term (entity-canonical-name entity) :trigram)
                               (prepare-lexical-term (entity-slug entity) :trigram)
                               (mapcar (lambda (alias) (prepare-lexical-term alias :alias))
                                       (entity-aliases entity)))))))

(defmethod resolver-name ((resolver lexical-resolver)) "lexical")

(defmethod index-cluster ((resolver lexical-resolver) backend snapshot)
  (declare (ignore backend))
  (let ((index (make-hash-table :test 'equal)))
    (dolist (entity (snapshot-entities snapshot))
      (let ((entry (lexical-entry-for entity)))
        (setf (gethash (lexical-entry-qid entry) index) entry)))
    (sb-thread:with-mutex ((lexical-index-lock resolver))
      (setf (gethash (copy-seq (snapshot-cluster-id snapshot)) (lexical-indexes resolver)) index)))
  (values))

(defmethod note-entities ((resolver lexical-resolver) backend cluster-id entities)
  (declare (ignore backend))
  (when entities
    (let ((entries (mapcar #'lexical-entry-for entities))
          (indexes (lexical-indexes resolver)))
      (sb-thread:with-mutex ((lexical-index-lock resolver))
        (let ((index (or (gethash cluster-id indexes)
                         (setf (gethash (copy-seq cluster-id) indexes) (make-hash-table :test 'equal)))))
          (dolist (entry entries)
            (setf (gethash (lexical-entry-qid entry) index) entry))))))
  (values))

(defmethod drop-cluster-index ((resolver lexical-resolver) cluster-id)
  (sb-thread:with-mutex ((lexical-index-lock resolver))
    (remhash cluster-id (lexical-indexes resolver))))

(defun lexical-candidate (entry queries threshold)
  (let ((best-score 0d0)
        (best-kind nil)
        (best-term nil))
    ;; For equally scored fields, prefer the first one in the entry, then the
    ;; first query text. Keep the matched entity text for the candidate display.
    (dolist (term (lexical-entry-terms entry))
      (dolist (query queries)
        (let ((score (lexical-term-score query term)))
          (when (> score best-score)
            (setf best-score score
                  best-term term
                  best-kind (if (or (eq :alias (lexical-term-kind term))
                                    (eq :alias (lexical-term-kind query)))
                                :alias
                                :trigram))))))
    (when (and best-term (>= best-score threshold))
      (make-instance 'candidate :qid (copy-seq (lexical-entry-qid entry))
                                :score best-score :match-kind best-kind
                                :matched-text (copy-seq (lexical-term-text best-term))))))

(defun lexical-candidate-before-p (left right)
  (let ((left-score (candidate-score left))
        (right-score (candidate-score right)))
    (or (> left-score right-score)
        (and (= left-score right-score)
             (string< (candidate-qid left) (candidate-qid right))))))

(defmethod resolve-candidates ((resolver lexical-resolver) cluster-id query
                               &key aliases type-slug (limit 5))
  (unless (typep limit '(integer 0))
    (invalid "limit" "Expected a nonnegative integer, got ~S." limit))
  (when (zerop limit) (return-from resolve-candidates (values nil nil)))
  (let ((queries (remove nil (cons (prepare-lexical-term query :trigram)
                                  (mapcar (lambda (alias) (prepare-lexical-term alias :alias)) aliases)))))
    (unless queries (return-from resolve-candidates (values nil nil)))
    (let* (;; Entries are replaced wholesale, so readers can score them outside the lock.
           (entries (sb-thread:with-mutex ((lexical-index-lock resolver))
                      (let ((index (gethash cluster-id (lexical-indexes resolver))))
                        (when index
                          (loop for entry being the hash-values of index
                                when (or (null type-slug) (equal type-slug (lexical-entry-type-slug entry)))
                                  collect entry)))))
           (threshold (lexical-resolver-threshold resolver))
           (ranked (sort (loop for entry in entries
                               for candidate = (lexical-candidate entry queries threshold)
                               when candidate collect candidate)
                         #'lexical-candidate-before-p)))
      (values (loop for candidate in ranked repeat limit collect candidate) nil))))
