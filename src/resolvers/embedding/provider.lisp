(defpackage #:cartulary.embedding
  (:use #:cl #:cartulary.core)
  (:export #:embedding-resolver #:make-embedding-resolver #:embed-texts
           #:entity-embedding-text #:text-hash #:encode-f32-le #:decode-f32-le
           #:top-k #:+dimension+ #:+model+ #:+cache-model+))

(in-package #:cartulary.embedding)

(defconstant +dimension+ 384)
(alexandria:define-constant +model+ "BAAI/bge-small-en-v1.5" :test #'string=)
(alexandria:define-constant +cache-model+ "bge-small-en-v1.5@aa8f8b060edb00e03bfdd08813a2949946c8ba55"
  :test #'string=)

(defun embedding-text (name aliases type summary)
  (format nil "~A; aka ~{~A~^, ~}; ~A; ~A" name aliases (or type "") (or summary "")))

(defun entity-embedding-text (entity)
  (embedding-text (or (entity-canonical-name entity) (entity-slug entity))
                  (entity-aliases entity) (entity-type-slug entity) (entity-summary entity)))

(defun text-hash (text)
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence :sha256 (sb-ext:string-to-octets text :external-format :utf-8))))

(defun encode-f32-le (vector)
  (check-type vector (simple-array single-float (384)))
  (let ((bytes (make-array (* 4 +dimension+) :element-type '(unsigned-byte 8))))
    (dotimes (i +dimension+)
      (let ((bits (sb-kernel:single-float-bits (aref vector i))))
        (dotimes (byte 4)
          (setf (aref bytes (+ (* i 4) byte)) (ldb (byte 8 (* 8 byte)) bits)))))
    (cl-base64:usb8-array-to-base64-string bytes)))

(defun decode-f32-le (string)
  (let ((bytes (cl-base64:base64-string-to-usb8-array string))
        (vector (make-array +dimension+ :element-type 'single-float)))
    (unless (= (length bytes) (* 4 +dimension+))
      (invalid "embedding" "Expected 384 little-endian floats."))
    (dotimes (i +dimension+ vector)
      (let ((bits (loop for byte below 4
                        sum (ash (aref bytes (+ (* i 4) byte)) (* byte 8)))))
        (setf (aref vector i) (sb-kernel:make-single-float (if (logbitp 31 bits) (- bits #x100000000) bits)))))))

(defun decode-embeddings (response count)
  (let ((data (gethash "data" response))
        (vectors (make-array count :initial-element nil)))
    (unless (and (vectorp data) (= (length data) count))
      (error "Wrong number of embeddings."))
    (loop for entry across data
          for i = (gethash "index" entry)
          for row = (gethash "embedding" entry)
          do (unless (and (typep i 'unsigned-byte) (< i count) (null (aref vectors i))
                          (vectorp row) (= (length row) +dimension+))
               (error "Invalid embedding row."))
             (setf (aref vectors i)
                   (map '(simple-array single-float (*))
                        (lambda (x) (coerce x 'single-float)) row))
             (unless (some (lambda (x) (/= x 0f0)) (aref vectors i))
               (error "Zero-length embedding.")))
    vectors))

(defun embed-texts (texts &key (url (or (uiop:getenv "CARTULARY_EMBEDDER_URL") "http://127.0.0.1:7979"))
                            (timeout 3))
  "Return vectors in input order and NIL, or NIL and T on provider failure.
URL is the base URL of the embedding service."
  (handler-case
      (if (zerop (length texts))
          (values #() nil)
          (let ((response (dex:request (concatenate 'string (string-right-trim "/" url) "/v1/embeddings")
                                    :method :post :headers '(("Content-Type" . "application/json"))
                                    :content (json-string (json-object "model" +model+ "input" (coerce texts 'vector)))
                                    :connect-timeout timeout :read-timeout timeout :max-redirects 0
                                    :force-binary t)))
            (values (decode-embeddings (parse-json response) (length texts)) nil)))
    (error () (values nil t))))
