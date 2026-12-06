(in-package #:cartulary.engine)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(catalog-gate-counters check-catalog-gate)))

(defun catalog-gate-counters (findings)
  "Plist of the four gate counters over FINDINGS."
  (loop for (counter . kinds) in +gate-finding-kinds+
        append (list counter (loop for kind in kinds sum (count-findings findings kind)))))

(defun gate-blocking-findings (findings)
  (let ((kinds (loop for (nil . kinds) in +gate-finding-kinds+ append kinds)))
    (remove-if-not (lambda (finding) (member (finding-kind finding) kinds)) findings)))

(defun check-catalog-gate (kb cluster-id &key agent-id)
  "Evaluate the four counters and commit :ready only when all are zero (or :draft when a ready
catalog has regressed). → (:gate-status :counters :blocking-samples)."
  (let ((cluster-id (check-cluster-id cluster-id)))
    (with-cluster-transaction (kb cluster-id state)
      (let* ((cluster (require-source-catalog (state-cluster state)))
             (findings (state-findings state))
             (counters (catalog-gate-counters findings))
             (ready (loop for (nil count) on counters by #'cddr always (zerop count)))
             (current (cluster-gate-status cluster))
             (target (cond (ready :ready) ((eq current :ready) :draft) (t current)))
             (new-state
               (if (eq target current)
                   state
                   (let ((changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                                    :agent-id agent-id))
                         (counts (json-object)))
                     (check-revision-mutable kb cluster)
                     (loop for (counter count) on counters by #'cddr
                           do (setf (gethash (kebab->snake counter) counts) count))
                     (changeset-update changeset :cluster-gate :cluster-id cluster-id :gate-status target)
                     (changeset-insert changeset
                                       (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id :kind :gate-changed
                                                             :actor agent-id :created-at (now-timestamp)
                                                             :payload (json-object "from" (vocab-string current)
                                                                                   "to" (vocab-string target)
                                                                                   "counters" counts)))
                     (commit-to-state kb state changeset))))
             (blocking (gate-blocking-findings findings))
             (counter-object (json-object)))
        (loop for (counter count) on counters by #'cddr
              do (setf (gethash (kebab->snake counter) counter-object) count))
        (list :gate-status (cluster-gate-status (state-cluster new-state))
              :counters counter-object
              :blocking-samples (subseq blocking 0 (min 20 (length blocking))))))))
