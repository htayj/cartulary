(in-package #:cartulary.core)

(alexandria:define-constant +snapshot-record-slots+
    '((entity . entities)
      (fact . facts)
      (justification . justifications)
      (schema-card . schema-cards)
      (predicate-def . predicate-defs)
      (source-anchor . anchors)
      (cq-resolution . cq-resolutions)
      (alignment . alignments)
      (synthesis-profile . profiles)
      (derivation . derivations)
      (rule . rules))
  :test #'equal
  :documentation "Record class → snapshot slot, in canonical export order.")

(defclass cluster-snapshot ()
  ((cluster :initarg :cluster :reader snapshot-cluster)
   (entities :initarg :entities :initform '() :reader snapshot-entities)
   (facts :initarg :facts :initform '() :reader snapshot-facts)
   (justifications :initarg :justifications :initform '() :reader snapshot-justifications)
   (schema-cards :initarg :schema-cards :initform '() :reader snapshot-schema-cards)
   (predicate-defs :initarg :predicate-defs :initform '() :reader snapshot-predicate-defs)
   (anchors :initarg :anchors :initform '() :reader snapshot-anchors)
   (cq-resolutions :initarg :cq-resolutions :initform '() :reader snapshot-cq-resolutions)
   (alignments :initarg :alignments :initform '() :reader snapshot-alignments)
   (profiles :initarg :profiles :initform '() :reader snapshot-profiles)
   (derivations :initarg :derivations :initform '() :reader snapshot-derivations)
   (rules :initarg :rules :initform '() :reader snapshot-rules))
  (:documentation "Every record of one cluster as loaded by LOAD-CLUSTER-SNAPSHOT."))

(defun make-cluster-snapshot (&rest initargs &key cluster &allow-other-keys)
  (unless (typep cluster 'cluster)
    (invalid "cluster" "A snapshot requires a cluster record, not ~S." cluster))
  (apply #'make-instance 'cluster-snapshot initargs))

(defun snapshot-version (snapshot)
  (cluster-version (snapshot-cluster snapshot)))

(defun snapshot-cluster-id (snapshot)
  (cluster-id (snapshot-cluster snapshot)))

(defun snapshot-records (snapshot &key (include-justifications t))
  "All records except the cluster, grouped in canonical order and sorted by key within each group."
  (loop for (class-name . slot) in +snapshot-record-slots+
        unless (and (not include-justifications) (eq class-name 'justification))
          append (stable-sort (copy-list (slot-value snapshot slot)) #'string<
                              :key #'record-sort-key)))
