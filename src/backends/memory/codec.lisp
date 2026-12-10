(in-package #:cartulary.memory)

(defun record-table-name (record)
  "The snapshot record class that stores RECORD."
  (or (car (find-if (lambda (entry) (typep record (car entry))) +snapshot-record-slots+))
      (error "~S has no snapshot table." record)))

(defun pack-vector-rows (rows)
  "ROWS: list of (qid vector); → row-major single-float matrix."
  (let ((matrix (make-array (* (length rows) +embedding-dimension+) :element-type 'single-float)))
    (loop for (nil vector) in rows
          for offset from 0 by +embedding-dimension+
          do (replace matrix vector :start1 offset))
    matrix))
