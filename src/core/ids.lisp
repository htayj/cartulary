(in-package #:cartulary.core)

(alexandria:define-constant +cluster-id-body+ "[a-z0-9-]+(?:/[a-z0-9.-]+)?(?:@rev[1-9][0-9]*)?"
  :test #'string=)
(alexandria:define-constant +slug-body+ "[a-z0-9*+=!?_.-]{1,128}"
  :test #'string=)

(alexandria:define-constant +cluster-id-pattern+
    (format nil "^~A$" +cluster-id-body+) :test #'string=)
(alexandria:define-constant +slug-pattern+
    (format nil "^~A$" +slug-body+) :test #'string=)
(alexandria:define-constant +qid-pattern+
    (format nil "^~A#~A$" +cluster-id-body+ +slug-body+) :test #'string=)
(alexandria:define-constant +ref-pattern+
    (format nil "^(?:~A#)?~A$" +cluster-id-body+ +slug-body+) :test #'string=)
(alexandria:define-constant +uuid-pattern+
    "^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$" :test #'string=)
(alexandria:define-constant +uuid-v7-pattern+
    "^[0-9a-f]{8}-[0-9a-f]{4}-7[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$" :test #'string=)

(defparameter *cluster-id-scanner* (ppcre:create-scanner +cluster-id-pattern+))
(defparameter *slug-scanner* (ppcre:create-scanner +slug-pattern+))
(defparameter *qid-scanner* (ppcre:create-scanner +qid-pattern+))
(defparameter *ref-scanner* (ppcre:create-scanner +ref-pattern+))
(defparameter *uuid-scanner* (ppcre:create-scanner +uuid-pattern+))
(defparameter *uuid-v7-scanner* (ppcre:create-scanner +uuid-v7-pattern+))

(defun matches-p (scanner value)
  (and (stringp value) (ppcre:scan scanner value) t))

(defun valid-cluster-id-p (value) (matches-p *cluster-id-scanner* value))
(defun valid-slug-p (value) (matches-p *slug-scanner* value))
(defun valid-qid-p (value) (matches-p *qid-scanner* value))
(defun valid-ref-p (value) (matches-p *ref-scanner* value))
(defun valid-uuid-p (value) (matches-p *uuid-scanner* value))
(defun uuid-v7-p (value) (matches-p *uuid-v7-scanner* value))

(defun check-cluster-id (value &key (field "cluster"))
  (if (valid-cluster-id-p value) value (invalid field "~S is not a cluster id." value)))

(defun check-slug (value &key (field "slug"))
  (if (valid-slug-p value) value (invalid field "~S is not a slug." value)))

(defun check-qid (value &key (field "qid"))
  (if (valid-qid-p value) value (invalid field "~S is not a qualified entity id." value)))

(defun check-uuid (value &key (field "id"))
  (if (valid-uuid-p value) value (invalid field "~S is not a UUID." value)))

(defun make-qid (cluster-id slug)
  (format nil "~A#~A" (check-cluster-id cluster-id) (check-slug slug)))

(defun parse-qid (qid &key (field "qid"))
  "Split QID into (values cluster-id slug)."
  (check-qid qid :field field)
  (let ((hash (position #\# qid)))
    (values (subseq qid 0 hash) (subseq qid (1+ hash)))))

(defun qid-cluster-id (qid) (nth-value 0 (parse-qid qid)))
(defun qid-slug (qid) (nth-value 1 (parse-qid qid)))

(defun resolve-ref (ref default-cluster-id &key (field "ref"))
  "A wire Ref is a QID or a bare slug resolved inside DEFAULT-CLUSTER-ID."
  (cond ((valid-qid-p ref) ref)
        ((valid-slug-p ref) (make-qid default-cluster-id ref))
        (t (invalid field "~S is neither a QID nor a slug." ref))))

(defun cluster-id-revision (cluster-id)
  "Revision number of a @revN cluster id, or NIL."
  (check-cluster-id cluster-id)
  (let ((at (search "@rev" cluster-id)))
    (and at (parse-integer cluster-id :start (+ at 4)))))

(defun cluster-id-base (cluster-id)
  (check-cluster-id cluster-id)
  (subseq cluster-id 0 (or (search "@rev" cluster-id) (length cluster-id))))

(defun cluster-id-at-revision (cluster-id revision)
  (check-cluster-id (format nil "~A@rev~D" (cluster-id-base cluster-id) revision)))

;;; Time

(alexandria:define-constant +unix-epoch-universal-time+ 2208988800)

(defun unix-time-ms ()
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* seconds 1000) (floor microseconds 1000))))

(defun unix-ms->timestamp (unix-ms)
  "ISO 8601 UTC with millisecond precision, e.g. 2026-12-06T02:12:51.123Z."
  (multiple-value-bind (seconds millis) (floor unix-ms 1000)
    (multiple-value-bind (sec min hour day month year)
        (decode-universal-time (+ seconds +unix-epoch-universal-time+) 0)
      (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.~3,'0DZ"
              year month day hour min sec millis))))

(defun now-timestamp ()
  (unix-ms->timestamp (unix-time-ms)))

;;; UUIDv7 (RFC 9562 §5.7, monotonic via a 12-bit rand_a counter, §6.2 method 1)

(defvar *uuid-lock* (bt:make-lock "cartulary-uuid"))
(defvar *uuid-random-state* nil)
(defvar *uuid-last-ms* 0)
(defvar *uuid-counter* 0)

(defun reset-uuid-state ()
  (setf *uuid-random-state* nil
        *uuid-last-ms* 0
        *uuid-counter* 0))

(pushnew 'reset-uuid-state sb-ext:*init-hooks*)

(defun uuid-random (limit)
  (random limit (or *uuid-random-state*
                    (setf *uuid-random-state* (make-random-state t)))))

(defun next-uuid-v7-fields ()
  (bt:with-lock-held (*uuid-lock*)
    (let ((now (unix-time-ms)))
      (cond ((> now *uuid-last-ms*)
             (setf *uuid-last-ms* now
                   *uuid-counter* (uuid-random #x800)))
            ((< *uuid-counter* #xFFF)
             (incf *uuid-counter*))
            (t
             (incf *uuid-last-ms*)
             (setf *uuid-counter* (uuid-random #x800))))
      (values *uuid-last-ms* *uuid-counter* (uuid-random (ash 1 62))))))

(defun make-uuid-v7 ()
  (multiple-value-bind (unix-ms counter rand-b) (next-uuid-v7-fields)
    (let* ((value (logior (ash (ldb (byte 48 0) unix-ms) 80)
                          (ash 7 76)
                          (ash counter 64)
                          (ash 2 62)
                          rand-b))
           (hex (format nil "~(~32,'0X~)" value)))
      (format nil "~A-~A-~A-~A-~A"
              (subseq hex 0 8) (subseq hex 8 12) (subseq hex 12 16)
              (subseq hex 16 20) (subseq hex 20 32)))))

(defun uuid-v7-unix-ms (uuid)
  (unless (uuid-v7-p uuid)
    (invalid "id" "~S is not a UUIDv7." uuid))
  (parse-integer (remove #\- (subseq uuid 0 13)) :radix 16))

(defparameter *cartulary-uuid-namespace*
  (uuid:make-v5-uuid uuid:+namespace-url+ "urn:cartulary:inferred")
  "Fixed RFC 4122/9562 UUIDv5 namespace for deterministic synthetic ids.")

(defun make-uuid-v5 (name &optional (namespace *cartulary-uuid-namespace*))
  "Deterministic lowercase UUIDv5 derived from NAMESPACE and NAME."
  (string-downcase (princ-to-string (uuid:make-v5-uuid namespace name))))
