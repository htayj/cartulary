(in-package #:cartulary.bench)

(defun export-pair (backend id directory label)
  (let ((snapshot (load-cluster-snapshot backend id)))
    (dolist (format '(:jsonl :trig))
      (with-open-file (out (merge-pathnames (format nil "~A.~(~A~)" label format) directory)
                           :direction :output :if-exists :supersede :external-format :utf-8)
        (write-snapshot format snapshot out)))))

(defun unified-diff (directory extension)
  (let ((filename (format nil "change.~A.diff" extension)))
    (multiple-value-bind (text stderr status)
        (uiop:run-program (list "git" "diff" "--no-index" "--no-color" "--no-ext-diff" "--unified=3"
                                "--" (format nil "before.~A" extension) (format nil "after.~A" extension))
                          :directory directory :ignore-error-status t :output :string :error-output :string)
      (unless (= 1 status) (error "Expected differences in ~A (git exit ~D): ~A" extension status stderr))
      (with-open-file (out (merge-pathnames filename directory) :direction :output :if-exists :supersede
                           :external-format :utf-8)
        (write-string text out))
      (let ((added 0) (removed 0))
        (with-input-from-string (in text)
          (loop for line = (read-line in nil) while line
                do (cond ((or (alexandria:starts-with-subseq "+++ " line)
                              (alexandria:starts-with-subseq "--- " line)))
                         ((alexandria:starts-with #\+ line) (incf added))
                         ((alexandria:starts-with #\- line) (incf removed)))))
        (json-object "patch" filename "diff_lines" (count #\Newline text)
                     "added" added "removed" removed "changed_lines" (+ added removed))))))

(defun diff-id (n)
  ;; Stable IDs keep snapshot sort order and diff hunks comparable across backends.
  (format nil "01a248a6-7c00-7000-8000-~12,'0D" n))

(defun diffability (backend directory)
  (let* ((id "diffability") (qid (make-qid id "console"))
         (created "2026-12-06T00:00:00.000Z")
         (cluster (make-instance 'source-catalog-cluster :id id :created-at created))
         (question (make-instance 'competency-question :id (diff-id 1) :domain-pack "bench"
                                  :cq-code "BENCH-CONSOLE" :question-text "Which interfaces are exposed?"))
         (base (make-instance 'changeset :cluster-id id :expected-version 0 :cluster-record cluster :agent-id "author"
                               :commit-id (diff-id 2) :created-at created))
         (old-id (diff-id 3)))
    (ensure-competency-pack backend (make-instance 'competency-pack :name "bench" :questions (list question)))
    (changeset-insert base (make-entity :cluster-id id :slug "console" :canonical-name "Console"))
    (changeset-insert base (make-instance 'fact :id old-id :cluster-id id :subject qid :predicate "interface"
                                          :object (make-literal-object "serial") :asserted-by "author"
                                          :source-ref "spec v1"))
    (changeset-upsert base (make-instance 'cq-resolution :cluster-id id :cq-code "BENCH-CONSOLE"))
    (let* ((version (commit-changeset backend base))
           (now "2026-12-06T00:01:00.000Z")
           (cs (make-instance 'changeset :cluster-id id :expected-version version :agent-id "reviewer"
                               :created-at now :commit-id (diff-id 4)))
           (fact-ids '()))
      (export-pair backend id directory "before")
      (changeset-update cs :fact-status :fact-id old-id :status :retracted :retracted-at now)
      (dolist (interface '("rpc" "cli" "http"))
        (let ((new-id (diff-id (+ 5 (length fact-ids)))))
          (push new-id fact-ids)
          (changeset-insert cs (make-instance 'fact :id new-id :cluster-id id :subject qid
                                              :predicate "interface" :object (make-literal-object interface)
                                              :asserted-by "reviewer" :created-at now :source-ref "interface spec v2"))))
      (changeset-update cs :entity-aliases :qid qid :aliases '("Operator console"))
      (changeset-upsert cs (make-instance 'cq-resolution :cluster-id id :cq-code "BENCH-CONSOLE"
                                          :status :answered :supporting-fact-ids (nreverse fact-ids)
                                          :updated-at now :rationale "The revised specification enumerates three interfaces."))
      (commit-changeset backend cs)
      (export-pair backend id directory "after"))
    (json-object "script" "Retract one fact, add three facts and one alias, answer one competency question"
                 "jsonl" (unified-diff directory "jsonl") "trig" (unified-diff directory "trig"))))
