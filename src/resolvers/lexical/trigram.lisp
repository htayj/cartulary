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
  (let ((padded (concatenate 'string "  " text "  ")))
    (sort (loop for start below (- (length padded) 2)
                collect (subseq padded start (+ start 3)))
          #'string<)))

(defun lexical-token-set (text)
  "Normalize each alphanumeric run independently and return the sorted set."
  (sort (delete-duplicates
         (loop for start = (position-if #'alphanumericp text)
                 then (position-if #'alphanumericp text :start end)
               for end = (and start (position-if-not #'alphanumericp text :start start))
               while start
               for token = (normalize-term (subseq text start end))
               unless (zerop (length token)) collect token
               while end)
         :test #'string=)
        #'string<))

(defun prepare-lexical-term (text kind)
  (when text
    (let ((normalized (normalize-term text)))
      (unless (zerop (length normalized))
        (make-lexical-term :text (copy-seq text) :kind kind
                           :trigrams (padded-trigrams normalized)
                           :tokens (lexical-token-set text))))))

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

(defun lexical-term-score (query target)
  (max (sorted-dice (lexical-term-trigrams query) (lexical-term-trigrams target))
       (sorted-dice (lexical-term-tokens query) (lexical-term-tokens target))))
