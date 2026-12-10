(in-package #:cartulary.embedding)

(defclass embedding-resolver (entity-resolver)
  ((url :initarg :url :initform (or (uiop:getenv "CARTULARY_EMBEDDER_URL") "http://127.0.0.1:7979")
        :reader provider-url)
   (timeout :initarg :timeout :initform 3 :reader provider-timeout)
   (threshold :initarg :threshold :initform 0f0 :reader score-threshold)
   (indexes :initform (make-hash-table :test 'equal) :reader resolver-indexes)
   (lock :initform (bt:make-lock "embedding indexes") :reader resolver-lock)))

(defun make-embedding-resolver (&rest options &key url timeout threshold)
  "URL is the provider base URL, TIMEOUT is in seconds, THRESHOLD is the minimum cosine score."
  (declare (ignore url timeout threshold))
  (apply #'make-instance 'embedding-resolver options))

(defmethod resolver-name ((resolver embedding-resolver)) "embedding")

(defun request-vectors (resolver texts)
  (embed-texts texts :url (provider-url resolver) :timeout (provider-timeout resolver)))

(defstruct entry qid text hash type-slug)

(defstruct cluster-index
  backend entries matrix
  (positions (make-hash-table :test 'equal))
  ;; Pending entries are retried after an outage and never participate in a search.
  (pending (make-hash-table :test 'equal)))

(defun entity-entry (entity)
  (let ((text (entity-embedding-text entity)))
    (make-entry :qid (copy-seq (entity-qid entity)) :text text :hash (text-hash text)
                :type-slug (copy-seq (entity-type-slug entity)))))

(defun row-offset (position) (* position +dimension+))

(defun new-layout (backend entries previous)
  "Lay out sorted rows, retaining valid vectors for unchanged entries."
  (let* ((sorted (sort (coerce entries 'vector) #'string< :key #'entry-qid))
         (matrix (make-array (row-offset (length sorted)) :element-type 'single-float))
         (index (make-cluster-index :backend backend :entries sorted :matrix matrix)))
    (loop for item across sorted for i from 0
          for qid = (entry-qid item)
          for old = (and previous (gethash qid (cluster-index-positions previous)))
          do (setf (gethash qid (cluster-index-positions index)) i)
             (if (and old (not (gethash qid (cluster-index-pending previous)))
                      (equal (entry-hash item) (entry-hash (aref (cluster-index-entries previous) old))))
                 (replace matrix (cluster-index-matrix previous)
                          :start1 (row-offset i) :start2 (row-offset old) :end2 (row-offset (1+ old)))
                 (setf (gethash qid (cluster-index-pending index)) item)))
    index))

(defun apply-cached-rows (index qids matrix hashes)
  (when (and hashes (= (length hashes) (length qids))
             (= (length matrix) (row-offset (length qids))))
    (loop for qid across (coerce qids 'vector)
          for hash across (coerce hashes 'vector)
          for offset from 0 by +dimension+
          for item = (gethash qid (cluster-index-pending index))
          when (and item (equal hash (entry-hash item)))
            do (replace (cluster-index-matrix index)
                        (normalized-vector (subseq matrix offset (+ offset +dimension+)))
                        :start1 (row-offset (gethash qid (cluster-index-positions index))))
               (remhash qid (cluster-index-pending index)))))

(defun fill-pending (resolver cluster-id)
  "Fill pending embeddings for CLUSTER-ID without holding RESOLVER-LOCK across HTTP or backend I/O.
Returns (values ok-p index) where INDEX is the current cluster-index (or NIL if dropped)."
  (loop
    (multiple-value-bind (index batch backend)
        (bt:with-lock-held ((resolver-lock resolver))
          (let ((idx (gethash cluster-id (resolver-indexes resolver))))
            (if (null idx)
                (values nil nil nil)
                (let ((items '())
                      (count 0))
                  (maphash (lambda (qid entry)
                             (declare (ignore qid))
                             (when (< count 64)
                               (push entry items)
                               (incf count)))
                           (cluster-index-pending idx))
                  (values idx (nreverse items) (cluster-index-backend idx))))))
      (when (null index)
        (return (values t nil)))
      (when (null batch)
        (return (values t index)))
      (multiple-value-bind (vectors degraded)
          (request-vectors resolver (mapcar #'entry-text batch))
        (when degraded
          (return (values nil index)))
        (let ((rows (map 'list (lambda (entry vector)
                                 (list (entry-qid entry) (entry-hash entry) (normalized-vector vector)))
                         batch vectors)))
          (store-entity-vectors backend cluster-id +cache-model+ rows)
          (bt:with-lock-held ((resolver-lock resolver))
            (let ((current (gethash cluster-id (resolver-indexes resolver))))
              (when (and current (eq (cluster-index-backend current) backend))
                (loop for (qid hash vector) in rows
                      for pos = (gethash qid (cluster-index-positions current))
                      for cur-entry = (and pos (aref (cluster-index-entries current) pos))
                      when (and cur-entry (equal hash (entry-hash cur-entry)))
                        do (replace (cluster-index-matrix current) vector
                                    :start1 (row-offset pos))
                           (remhash qid (cluster-index-pending current)))))))))))

(defmethod index-cluster ((resolver embedding-resolver) backend snapshot)
  (let ((id (snapshot-cluster-id snapshot))
        (entries (mapcar #'entity-entry (snapshot-entities snapshot))))
    ;; Load cached vectors outside RESOLVER-LOCK so DB/HTTP I/O never stalls other clusters.
    (multiple-value-bind (qids matrix hashes)
        (load-entity-vectors backend id +cache-model+)
      (bt:with-lock-held ((resolver-lock resolver))
        (let* ((previous (gethash id (resolver-indexes resolver)))
               (index (new-layout backend entries (and previous (eq backend (cluster-index-backend previous))
                                                       previous))))
          (apply-cached-rows index qids matrix hashes)
          (setf (gethash id (resolver-indexes resolver)) index))))
    (nth-value 0 (fill-pending resolver id))))

(defun update-layout (backend previous changes)
  (if (and previous
           (every (lambda (entry) (gethash (entry-qid entry) (cluster-index-positions previous))) changes))
      ;; An update without insertions reuses the existing matrix and touches only the changed rows.
      (progn
        (dolist (entry changes)
          (let* ((qid (entry-qid entry))
                 (i (gethash qid (cluster-index-positions previous)))
                 (entries (cluster-index-entries previous)))
            (unless (equal (entry-hash entry) (entry-hash (aref entries i)))
              (setf (aref entries i) entry
                    (gethash qid (cluster-index-pending previous)) entry))))
        previous)
      (let ((all (make-hash-table :test 'equal)))
        (when previous
          (loop for entry across (cluster-index-entries previous) do (setf (gethash (entry-qid entry) all) entry)))
        (dolist (entry changes) (setf (gethash (entry-qid entry) all) entry))
        (new-layout backend (alexandria:hash-table-values all) previous))))

(defmethod note-entities ((resolver embedding-resolver) backend cluster-id entities)
  (let ((changes (map 'list #'entity-entry entities)))
    (bt:with-lock-held ((resolver-lock resolver))
      (let* ((previous (gethash cluster-id (resolver-indexes resolver)))
             (index (update-layout backend (and previous (eq backend (cluster-index-backend previous)) previous)
                                   changes)))
        (setf (gethash cluster-id (resolver-indexes resolver)) index)))
    (nth-value 0 (fill-pending resolver cluster-id))))

(defmethod drop-cluster-index ((resolver embedding-resolver) cluster-id)
  (bt:with-lock-held ((resolver-lock resolver))
    (remhash cluster-id (resolver-indexes resolver))))

(defmethod resolve-candidates ((resolver embedding-resolver) cluster-id query &key aliases type-slug (limit 5))
  (unless (typep limit 'unsigned-byte) (invalid "limit" "Expected a nonnegative integer."))
  (when (zerop limit) (return-from resolve-candidates (values nil nil)))
  (multiple-value-bind (vectors degraded)
      (request-vectors resolver (list (embedding-text query aliases type-slug nil)))
    (when degraded (return-from resolve-candidates (values nil t)))
    (let ((query-vector (normalized-vector (aref vectors 0))))
      (loop
        (multiple-value-bind (ok idx) (fill-pending resolver cluster-id)
          (unless ok (return-from resolve-candidates (values nil t)))
          (unless idx (return-from resolve-candidates (values nil nil))))
        (bt:with-lock-held ((resolver-lock resolver))
          (let ((index (gethash cluster-id (resolver-indexes resolver))))
            (unless index (return-from resolve-candidates (values nil nil)))
            (when (zerop (hash-table-count (cluster-index-pending index)))
              (let* ((entries (cluster-index-entries index))
                     (eligible (when type-slug
                                 (map 'simple-bit-vector
                                      (lambda (entry) (if (equal type-slug (entry-type-slug entry)) 1 0))
                                      entries))))
                (return-from resolve-candidates
                  (values
                   (loop for (position . cosine) in (top-k (cluster-index-matrix index) (length entries)
                                                            query-vector limit eligible)
                         for entry = (aref entries position)
                         for score = (min 1f0 (max 0f0 cosine))
                         when (>= cosine (score-threshold resolver))
                           collect (make-instance 'candidate :qid (copy-seq (entry-qid entry)) :match-kind :embedding
                                                  :score score :matched-text (copy-seq (entry-text entry))))
                   nil))))))))))
