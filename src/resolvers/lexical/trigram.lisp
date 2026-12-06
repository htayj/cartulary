(defpackage #:cartulary.lexical
  (:use #:cl #:cartulary.core)
  (:export #:lexical-resolver #:make-lexical-resolver #:lexical-resolver-threshold))

(in-package #:cartulary.lexical)

(defstruct lexical-term
  text
  kind
  trigrams
  tokens)

(defun padded-trigrams (text)
  "Return the sorted character trigram multiset of normalized TEXT."
  (declare (type string text) (optimize (speed 3)))
  (let* ((size (+ 2 (length text)))
         (grams (make-array size :element-type '(unsigned-byte 64)))
         (window (logior (ash 32 21) 32)))
    (dotimes (i size)
      (let ((code (if (< i (length text)) (char-code (char text i)) 32)))
        (setf window (logior (ash (ldb (byte 42 0) window) 21) code)
              (aref grams i) window)))
    (sort grams #'<)))

(defun ascii-text-p (text)
  (or (typep text 'simple-base-string) (every (lambda (c) (< (char-code c) 128)) text)))

(defun lexical-token-set (text folded normalized ascii)
  "Split at the original alphanumeric boundaries. Unicode composition can cross them."
  (when (every #'alphanumericp text)
    (return-from lexical-token-set (list normalized)))
  (sort (delete-duplicates
         (loop for start = (position-if #'alphanumericp text)
                 then (position-if #'alphanumericp text :start end)
               for end = (and start (position-if-not #'alphanumericp text :start start))
               while start
               for token = (if ascii (subseq folded start end)
                               (let ((run (subseq text start end)))
                                 (if (ascii-text-p run) (string-downcase run)
                                     ;; Only mixed Unicode terms need a separately folded run.
                                     (normalize-term run))))
               unless (zerop (length token)) collect token
               while end)
         :test #'string=)
        #'string<))

(defun prepare-lexical-term (text kind)
  (when text
    (let* ((ascii (ascii-text-p text))
           (folded (if ascii
                       (string-downcase text)
                       (cartulary.core::nfkc-lowercase text)))
           (normalized (remove-if-not #'alphanumericp folded)))
      (unless (zerop (length normalized))
        (make-lexical-term :text (copy-seq text) :kind kind
                           :trigrams (padded-trigrams normalized)
                           :tokens (lexical-token-set text folded normalized ascii))))))

(defun sorted-dice (left right)
  "Compute Dice for sorted string lists, counting repeated strings when present."
  (let ((size (+ (length left) (length right)))
        (overlap 0))
    (loop while (and left right)
          do (cond ((string= (first left) (first right))
                    (incf overlap)
                    (pop left)
                    (pop right))
                   ((string< (first left) (first right)) (pop left))
                   (t (pop right))))
    (if (zerop size) 0d0 (/ (* 2d0 overlap) size))))

(defun trigram-dice (left right)
  (declare (type (simple-array (unsigned-byte 64) (*)) left right) (optimize (speed 3)))
  (let ((i 0) (j 0) (overlap 0))
    (loop while (and (< i (length left)) (< j (length right)))
          for a = (aref left i) for b = (aref right j)
          do (cond ((< a b) (incf i))
                   ((> a b) (incf j))
                   (t (incf i) (incf j) (incf overlap))))
    (/ (* 2d0 overlap) (+ (length left) (length right)))))

(defun lexical-term-score (query target)
  (max (trigram-dice (lexical-term-trigrams query) (lexical-term-trigrams target))
       (sorted-dice (lexical-term-tokens query) (lexical-term-tokens target))))
