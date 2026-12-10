(in-package #:cartulary.embedding)

(defun normalized-vector (vector)
  "Copy and normalize a provider or cached row. Double precision avoids f32 overflow in the norm."
  (check-type vector (simple-array single-float (#.+dimension+)))
  (let ((norm (sqrt (loop for x across vector sum (expt (float x 1d0) 2) of-type double-float))))
    (when (zerop norm) (invalid "embedding" "A zero vector has no cosine similarity."))
    (map '(simple-array single-float (*)) (lambda (x) (coerce (/ x norm) 'single-float)) vector)))

(declaim (inline row-dot))
(defun row-dot (matrix offset query)
  ;; The checked public entry point proves both array bounds before entering this kernel.
  (declare (type (simple-array single-float (*)) matrix)
           (type (simple-array single-float (#.+dimension+)) query)
           (type fixnum offset) (optimize (speed 3) (safety 0) (debug 0)))
  (let ((sum 0f0))
    (dotimes (j +dimension+ sum)
      (incf sum (* (aref matrix (the fixnum (+ offset j))) (aref query j))))))

(defun top-k (matrix n query k &optional eligible)
  "Scan normalized rows, returning (row-index . cosine) pairs best first.
ELIGIBLE, if supplied, selects rows with a set bit. Equal scores retain the lower row index. The resolver builds rows in QID order."
  (declare (type (simple-array single-float (*)) matrix)
           (type (simple-array single-float (#.+dimension+)) query)
           (type (or null simple-bit-vector) eligible)
           (type (integer 0 #.(floor most-positive-fixnum +dimension+)) n) (type unsigned-byte k) (optimize (speed 3)))
  (unless (= (length matrix) (* n +dimension+)) (error "Matrix length does not match the row count."))
  (when (and eligible (/= (length eligible) n)) (error "Wrong eligibility mask length."))
  (let* ((capacity (min n k))
         (indices (make-array capacity :element-type 'fixnum))
         (scores (make-array capacity :element-type 'single-float))
         (used 0))
    (declare (fixnum used))
    (when (plusp capacity)
      (loop for i below n when (or (null eligible) (= 1 (sbit eligible i))) do
        (let ((score (row-dot matrix (the fixnum (* i +dimension+)) query)))
          ;; k is normally five. Most rows only compare with the current cutoff.
          (when (or (< used capacity) (> score (aref scores (1- capacity))))
            (let ((pos (min used (1- capacity))))
              (loop while (and (> pos 0) (> score (aref scores (1- pos))))
                    do (setf (aref scores pos) (aref scores (1- pos))
                             (aref indices pos) (aref indices (1- pos)))
                       (decf pos))
              (setf (aref indices pos) i (aref scores pos) score)
              (when (< used capacity) (incf used)))))))
    (loop for pos below used collect (cons (aref indices pos) (aref scores pos)))))
