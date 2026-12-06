(in-package #:cartulary.core)

(defun nfkc-lowercase (string)
  (sb-unicode:lowercase (sb-unicode:normalize-string string :nfkc)))

(defun normalize-term (string)
  "Exact-match key: NFKC, lowercase, alphanumerics only. \"PDP-11\" and \"pdp 11\" both → \"pdp11\"."
  (remove-if-not #'alphanumericp (nfkc-lowercase string)))

(defun slug-char-p (char)
  (or (char<= #\a char #\z)
      (char<= #\0 char #\9)
      (find char "*+=!?_.-")))

(defun slugify (string &key (field "slug"))
  "Map arbitrary text to a slug: NFKC, lowercase, other characters → '-', runs collapsed, ends trimmed."
  (let* ((mapped (map 'string (lambda (char) (if (slug-char-p char) char #\-))
                      (nfkc-lowercase string)))
         (collapsed (with-output-to-string (out)
                      (loop for previous = nil then char
                            for char across mapped
                            unless (and (char= char #\-) (eql previous #\-))
                              do (write-char char out))))
         (trimmed (string-trim "-" collapsed))
         (slug (string-right-trim "-" (subseq trimmed 0 (min 128 (length trimmed))))))
    (if (valid-slug-p slug)
        slug
        (invalid field "~S has no slug characters." string))))
