(in-package #:cartulary.core)

;;; String encoding & ASCII normalization for Genera / LMCS safety

(defparameter *ascii-lossy-table*
  (let ((ht (make-hash-table :test 'eql)))
    (dolist (pair '((#x2014 . "--")   ; em dash
                    (#x2013 . "-")    ; en dash
                    (#x2012 . "-")    ; figure dash
                    (#x2015 . "--")   ; horizontal bar
                    (#x2018 . "'")    ; left single quote
                    (#x2019 . "'")    ; right single quote
                    (#x201A . "'")    ; single low-9 quote
                    (#x201C . "\"")   ; left double quote
                    (#x201D . "\"")   ; right double quote
                    (#x201E . "\"")   ; double low-9 quote
                    (#x2026 . "...")  ; ellipsis
                    (#x00A0 . " ")    ; non-breaking space
                    (#x00D7 . "x")    ; multiplication sign
                    (#x2264 . "<=")   ; less-than or equal
                    (#x2265 . ">=")   ; greater-than or equal
                    (#x2192 . "->")   ; right arrow
                    (#x2190 . "<-")   ; left arrow
                    (#x2194 . "<->")  ; left-right arrow
                    (#x00B1 . "+/-")  ; plus-minus
                    (#x2022 . "*")    ; bullet
                    (#x00C0 . "A") (#x00C1 . "A") (#x00C2 . "A") (#x00C3 . "A") (#x00C4 . "A") (#x00C5 . "A")
                    (#x00E0 . "a") (#x00E1 . "a") (#x00E2 . "a") (#x00E3 . "a") (#x00E4 . "a") (#x00E5 . "a")
                    (#x00C7 . "C") (#x00E7 . "c")
                    (#x00C8 . "E") (#x00C9 . "E") (#x00CA . "E") (#x00CB . "E")
                    (#x00E8 . "e") (#x00E9 . "e") (#x00EA . "e") (#x00EB . "e")
                    (#x00CC . "I") (#x00CD . "I") (#x00CE . "I") (#x00CF . "I")
                    (#x00EC . "i") (#x00ED . "i") (#x00EE . "i") (#x00EF . "i")
                    (#x00D1 . "N") (#x00F1 . "n")
                    (#x00D2 . "O") (#x00D3 . "O") (#x00D4 . "O") (#x00D5 . "O") (#x00D6 . "O") (#x00D8 . "O")
                    (#x00F2 . "o") (#x00F3 . "o") (#x00F4 . "o") (#x00F5 . "o") (#x00F6 . "o") (#x00F8 . "o")
                    (#x00D9 . "U") (#x00DA . "U") (#x00DB . "U") (#x00DC . "U")
                    (#x00F9 . "u") (#x00FA . "u") (#x00FB . "u") (#x00FC . "u")
                    (#x00DD . "Y") (#x00FD . "y") (#x00FF . "y")
                    (#x00DF . "ss")))
      (setf (gethash (car pair) ht) (cdr pair)))
    ht))

(defun encode-export-string (text encoding &key strip-controls)
  "Encode TEXT according to ENCODING (:utf8, :ascii-lossy, :ascii-json-escape).
When STRIP-CONTROLS is true, control characters (< 0x20 or 0x7F) are replaced by spaces."
  (when text
    (ecase encoding
      (:utf8
       (if (and strip-controls (some (lambda (c) (let ((n (char-code c))) (or (< n 32) (= n 127)))) text))
           (map 'string (lambda (c) (let ((n (char-code c))) (if (or (< n 32) (= n 127)) #\Space c))) text)
           text))
      (:ascii-lossy
       (if (every (lambda (c)
                    (let ((n (char-code c)))
                      (if strip-controls (<= 32 n 126) (<= n 127))))
                  text)
           text
           (with-output-to-string (out)
             (loop for c across text
                   for code = (char-code c)
                   do (cond ((and strip-controls (or (< code 32) (= code 127)))
                             (write-char #\Space out))
                            ((<= code 127)
                             (write-char c out))
                            (t
                             (write-string (or (gethash code *ascii-lossy-table*) "?") out)))))))
      (:ascii-json-escape
       (if (every (lambda (c)
                    (let ((n (char-code c)))
                      (if strip-controls (<= 32 n 126) (<= n 126))))
                  text)
           text
           (with-output-to-string (out)
             (loop for c across text
                   for code = (char-code c)
                   do (cond ((and strip-controls (or (< code 32) (= code 127)))
                             (write-char #\Space out))
                            ((<= code 126)
                             (write-char c out))
                            (t
                             (write-json-unicode-escape code out))))))))))

(defun transform-json-strings (value fn)
  (typecase value
    (string (funcall fn value))
    (hash-table
     (let ((copy (make-hash-table :test 'equal :size (hash-table-count value))))
       (maphash (lambda (k v)
                  (setf (gethash (funcall fn k) copy) (transform-json-strings v fn)))
                value)
       copy))
    (cons (cons (transform-json-strings (car value) fn)
                (transform-json-strings (cdr value) fn)))
    (vector (map 'vector (lambda (item) (transform-json-strings item fn)) value))
    (t value)))

(defun copy-record-with-transform (record fn)
  (let ((copy (allocate-instance (class-of record))))
    (dolist (field (record-spec-fields (record-spec-for record)) copy)
      (let* ((slot (field-slot field))
             (kind (field-kind field))
             (val (slot-value record slot)))
        (setf (slot-value copy slot)
              (cond ((null val) nil)
                    ((eq kind :string) (funcall fn val))
                    ((equal kind '(:list :string)) (mapcar fn val))
                    ((eq kind :json) (transform-json-strings val fn))
                    ((and (eq kind :object-ref) (literal-object-p val))
                     (list :literal (transform-json-strings (object-literal-value val) fn)
                           (object-literal-datatype val)))
                    (t val)))))))

(defun transform-snapshot-strings (snapshot encoding)
  (if (eq encoding :utf8)
      snapshot
      (let ((fn (lambda (s) (encode-export-string s encoding))))
        (apply #'make-cluster-snapshot
               :cluster (copy-record-with-transform (snapshot-cluster snapshot) fn)
               (loop for (nil . slot) in +snapshot-record-slots+
                     append (list (alexandria:make-keyword slot)
                                  (mapcar (lambda (r) (copy-record-with-transform r fn))
                                          (slot-value snapshot slot))))))))

;;; Export filters: status, since-revision, subgraph, justifications, anchor batches

(defun fact-retracted-p (fact)
  (or (eq (fact-status fact) :retracted)
      (not (null (fact-retracted-at fact)))))

(defun fact-active-export-p (fact)
  (and (member (fact-status fact) '(:active :disputed :human-verified))
       (null (fact-retracted-at fact))))

(defun copy-snapshot-with (snapshot &rest overrides)
  (apply #'make-cluster-snapshot
         :cluster (getf overrides :cluster (snapshot-cluster snapshot))
         (loop for (nil . slot) in +snapshot-record-slots+
               for key = (alexandria:make-keyword slot)
               append (list key (if (get-properties overrides (list key))
                                    (getf overrides key)
                                    (slot-value snapshot slot))))))

(defun filter-snapshot-status (snapshot status)
  "Filter SNAPSHOT by STATUS (:all or :active). Returns (values filtered-snapshot retracted-ids)."
  (let ((retracted-ids (sort (loop for f in (snapshot-facts snapshot)
                                   when (fact-retracted-p f) collect (fact-id f))
                             #'string<)))
    (if (eq status :all)
        (values snapshot retracted-ids)
        (let* ((kept-facts (remove-if-not #'fact-active-export-p (snapshot-facts snapshot)))
               (kept-fact-ids (make-hash-table :test 'equal :size (max 16 (length kept-facts)))))
          (dolist (f kept-facts) (setf (gethash (fact-id f) kept-fact-ids) t))
          (let ((kept-justs (remove-if-not (lambda (j) (gethash (justification-fact-id j) kept-fact-ids))
                                           (snapshot-justifications snapshot))))
            (values (copy-snapshot-with snapshot :facts kept-facts :justifications kept-justs)
                    retracted-ids))))))

(defun collect-event-strings (payload key table)
  (when (hash-table-p payload)
    (let ((val (gethash key payload)))
      (cond ((stringp val) (setf (gethash val table) t))
            ((or (vectorp val) (listp val))
             (map nil (lambda (item) (when (stringp item) (setf (gethash item table) t))) val))))))

(defun event-cluster-version (event)
  (let ((payload (event-payload event)))
    (when (hash-table-p payload)
      (let ((v (gethash "cluster_version" payload)))
        (when (integerp v) v)))))

(defun snapshot-commit-timeline (snapshot events)
  "Sorted unique timestamps observed across SNAPSHOT and EVENTS."
  (let ((ts (make-hash-table :test 'equal)))
    (flet ((note (s) (when (and (stringp s) (plusp (length s))) (setf (gethash s ts) t))))
      (note (cluster-created-at (snapshot-cluster snapshot)))
      (dolist (e events) (note (event-created-at e)))
      (dolist (e (snapshot-entities snapshot)) (note (entity-created-at e)))
      (dolist (f (snapshot-facts snapshot))
        (note (fact-created-at f))
        (note (fact-retracted-at f)))
      (dolist (j (snapshot-justifications snapshot)) (note (justification-created-at j)))
      (dolist (sc (snapshot-schema-cards snapshot)) (note (schema-card-updated-at sc)))
      (dolist (cq (snapshot-cq-resolutions snapshot)) (note (cq-resolution-updated-at cq)))
      (dolist (a (snapshot-alignments snapshot)) (note (alignment-created-at a)))
      (dolist (p (snapshot-profiles snapshot)) (note (synthesis-profile-created-at p)))
      (dolist (d (snapshot-derivations snapshot)) (note (derivation-created-at d)))
      (dolist (r (snapshot-rules snapshot)) (note (rule-created-at r))))
    (sort (alexandria:hash-table-keys ts) #'string<)))

(defun filter-snapshot-since-revision (snapshot since-revision &key events)
  "Filter SNAPSHOT to records created, updated, or retracted strictly after SINCE-REVISION."
  (unless (and (integerp since-revision) (>= since-revision 0))
    (invalid "since_revision" "~S is not a non-negative integer." since-revision))
  (let ((current-version (snapshot-version snapshot)))
    (cond
      ((zerop since-revision) snapshot)
      ((>= since-revision current-version)
       (make-cluster-snapshot :cluster (snapshot-cluster snapshot)))
      (t
       (let ((changed-facts (make-hash-table :test 'equal))
             (before-facts (make-hash-table :test 'equal))
             (changed-entities (make-hash-table :test 'equal))
             (before-entities (make-hash-table :test 'equal))
             (changed-anchors (make-hash-table :test 'equal))
             (versioned-events (remove-if-not #'event-cluster-version events))
             (cutoff-ts nil))
         (if versioned-events
             (dolist (ev versioned-events)
               (let ((ver (event-cluster-version ev))
                     (payload (event-payload ev))
                     (ts (event-created-at ev)))
                 (if (> ver since-revision)
                     (progn
                       (dolist (k '("fact_ids" "fact_id" "retracted" "cascaded" "retracted_facts"))
                         (collect-event-strings payload k changed-facts))
                       (dolist (k '("created_entities" "updated_entities"))
                         (collect-event-strings payload k changed-entities))
                       (collect-event-strings payload "anchor_keys" changed-anchors))
                     (progn
                       (when (and ts (or (null cutoff-ts) (string> ts cutoff-ts)))
                         (setf cutoff-ts ts))
                       (dolist (k '("fact_ids" "fact_id"))
                         (collect-event-strings payload k before-facts))
                       (collect-event-strings payload "created_entities" before-entities)))))
             (let ((timeline (snapshot-commit-timeline snapshot events)))
               (when timeline
                 (let ((idx (min (1- since-revision) (1- (length timeline)))))
                   (setf cutoff-ts (nth idx timeline))))))
         (unless cutoff-ts
           (setf cutoff-ts (or (cluster-created-at (snapshot-cluster snapshot)) "")))
         (flet ((after-p (ts) (and (stringp ts) (string> ts cutoff-ts))))
           (let* ((kept-facts
                    (loop for f in (snapshot-facts snapshot)
                          for fid = (fact-id f)
                          when (or (gethash fid changed-facts)
                                   (and (not (gethash fid before-facts))
                                        (or (after-p (fact-created-at f))
                                            (after-p (fact-retracted-at f))))
                                   (after-p (fact-retracted-at f)))
                            collect f))
                  (kept-fact-ids (make-hash-table :test 'equal))
                  (kept-anchor-ids (make-hash-table :test 'equal))
                  (kept-preds (make-hash-table :test 'equal)))
             (dolist (f kept-facts)
               (setf (gethash (fact-id f) kept-fact-ids) t
                     (gethash (fact-predicate f) kept-preds) t)
               (dolist (aid (fact-anchor-ids f))
                 (setf (gethash aid kept-anchor-ids) t)))
             (let* ((kept-entities
                      (loop for e in (snapshot-entities snapshot)
                            for qid = (entity-qid e)
                            when (or (gethash qid changed-entities)
                                     (and (not (gethash qid before-entities))
                                          (after-p (entity-created-at e))))
                              collect e))
                    (kept-justs
                      (loop for j in (snapshot-justifications snapshot)
                            when (or (gethash (justification-fact-id j) kept-fact-ids)
                                     (after-p (justification-created-at j)))
                              collect j))
                    (kept-cards
                      (loop for sc in (snapshot-schema-cards snapshot)
                            when (after-p (schema-card-updated-at sc))
                              collect sc))
                    (kept-anchors
                      (loop for a in (snapshot-anchors snapshot)
                            when (or (gethash (source-anchor-id a) kept-anchor-ids)
                                     (gethash (source-anchor-anchor-key a) changed-anchors))
                              collect a))
                    (kept-cqs
                      (loop for cq in (snapshot-cq-resolutions snapshot)
                            when (after-p (cq-resolution-updated-at cq))
                              collect cq))
                    (kept-alignments
                      (loop for al in (snapshot-alignments snapshot)
                            when (after-p (alignment-created-at al))
                              collect al))
                    (kept-profiles
                      (loop for pr in (snapshot-profiles snapshot)
                            when (after-p (synthesis-profile-created-at pr))
                              collect pr))
                    (kept-derivations
                      (loop for d in (snapshot-derivations snapshot)
                            when (after-p (derivation-created-at d))
                              collect d))
                    (kept-rules
                      (loop for r in (snapshot-rules snapshot)
                            when (after-p (rule-created-at r))
                              collect r)))
               (dolist (sc kept-cards)
                 (dolist (p (schema-card-expected-predicates sc))
                   (setf (gethash p kept-preds) t)))
               (let ((kept-pdefs
                       (loop for pd in (snapshot-predicate-defs snapshot)
                             when (gethash (predicate-def-slug pd) kept-preds)
                               collect pd)))
                 (make-cluster-snapshot :cluster (snapshot-cluster snapshot)
                                        :entities kept-entities
                                        :facts kept-facts
                                        :justifications kept-justs
                                        :schema-cards kept-cards
                                        :predicate-defs kept-pdefs
                                        :anchors kept-anchors
                                        :cq-resolutions kept-cqs
                                        :alignments kept-alignments
                                        :profiles kept-profiles
                                        :derivations kept-derivations
                                        :rules kept-rules))))))))))

(defun parse-subgraph-seeds (subgraph cluster-id)
  (let ((raw (cond ((null subgraph) nil)
                   ((stringp subgraph)
                    (remove "" (mapcar (lambda (s) (string-trim '(#\Space #\Tab) s))
                                       (uiop:split-string subgraph :separator '(#\,)))
                            :test #'string=))
                   ((vectorp subgraph) (coerce subgraph 'list))
                   ((listp subgraph) subgraph)
                   (t (invalid "subgraph" "~S is not a list or comma-separated string of refs." subgraph)))))
    (mapcar (lambda (ref) (resolve-ref ref cluster-id :field "subgraph")) raw)))

(defun filter-snapshot-subgraph (snapshot subgraph &key (hops 0) (closed t))
  "Extract an N-hop induced subgraph from SNAPSHOT, referentially closed when CLOSED is true."
  (unless (and (integerp hops) (>= hops 0))
    (invalid "hops" "~S is not a non-negative integer." hops))
  (let* ((cluster-id (snapshot-cluster-id snapshot))
         (seeds (parse-subgraph-seeds subgraph cluster-id)))
    (if (null seeds)
        snapshot
        (let ((chosen (make-hash-table :test 'equal))
              (frontier '())
              (adj (make-hash-table :test 'equal)))
          (dolist (qid seeds)
            (unless (gethash qid chosen)
              (setf (gethash qid chosen) t)
              (push qid frontier)))
          ;; Build undirected entity-ref adjacency for hop expansion
          (when (plusp hops)
            (dolist (f (snapshot-facts snapshot))
              (when (entity-object-p (fact-object f))
                (let ((s (fact-subject f))
                      (o (object-qid (fact-object f))))
                  (push o (gethash s adj))
                  (push s (gethash o adj)))))
            (loop repeat hops
                  do (let ((next '()))
                       (dolist (q frontier)
                         (dolist (nbr (gethash q adj))
                           (unless (gethash nbr chosen)
                             (setf (gethash nbr chosen) t)
                             (push nbr next))))
                       (setf frontier next)
                       (when (null frontier) (return)))))
          (let* ((kept-entities (loop for e in (snapshot-entities snapshot)
                                      when (gethash (entity-qid e) chosen) collect e))
                 (kept-facts (loop for f in (snapshot-facts snapshot)
                                   when (and (gethash (fact-subject f) chosen)
                                             (or (not closed)
                                                 (not (entity-object-p (fact-object f)))
                                                 (gethash (object-qid (fact-object f)) chosen)))
                                     collect f))
                 (kept-fact-ids (make-hash-table :test 'equal))
                 (kept-anchor-ids (make-hash-table :test 'equal))
                 (kept-types (make-hash-table :test 'equal))
                 (kept-preds (make-hash-table :test 'equal))
                 (cards-by-type (make-hash-table :test 'equal)))
            (dolist (f kept-facts)
              (setf (gethash (fact-id f) kept-fact-ids) t
                    (gethash (fact-predicate f) kept-preds) t)
              (dolist (aid (fact-anchor-ids f))
                (setf (gethash aid kept-anchor-ids) t)))
            (dolist (sc (snapshot-schema-cards snapshot))
              (setf (gethash (schema-card-type-slug sc) cards-by-type) sc))
            ;; Include entity types and walk parent-type-slug / parent-type-slugs transitively
            (dolist (e kept-entities)
              (let ((queue (when (entity-type-slug e) (list (entity-type-slug e)))))
                (loop while queue
                      for ts = (pop queue)
                      unless (gethash ts kept-types)
                        do (setf (gethash ts kept-types) t)
                           (let ((sc (gethash ts cards-by-type)))
                             (when sc
                               (dolist (p (schema-card-parents sc))
                                 (unless (gethash p kept-types)
                                   (push p queue))))))))
            (let* ((kept-justs (loop for j in (snapshot-justifications snapshot)
                                     when (gethash (justification-fact-id j) kept-fact-ids)
                                       collect j))
                   (kept-anchors (loop for a in (snapshot-anchors snapshot)
                                       when (gethash (source-anchor-id a) kept-anchor-ids)
                                         collect a))
                   (kept-cards (loop for sc in (snapshot-schema-cards snapshot)
                                     when (gethash (schema-card-type-slug sc) kept-types)
                                       collect sc)))
              (dolist (sc kept-cards)
                (dolist (p (schema-card-expected-predicates sc))
                  (setf (gethash p kept-preds) t)))
              (let* ((pdefs-by-slug (make-hash-table :test 'equal)))
                (dolist (pd (snapshot-predicate-defs snapshot))
                  (setf (gethash (predicate-def-slug pd) pdefs-by-slug) pd))
                ;; Include declared inverses of kept predicates
                (dolist (slug (alexandria:hash-table-keys kept-preds))
                  (let ((pd (gethash slug pdefs-by-slug)))
                    (when (and pd (predicate-def-inverse-slug pd))
                      (setf (gethash (predicate-def-inverse-slug pd) kept-preds) t))))
                (let* ((kept-pdefs (loop for pd in (snapshot-predicate-defs snapshot)
                                         when (gethash (predicate-def-slug pd) kept-preds)
                                           collect pd))
                       (kept-cqs (loop for cq in (snapshot-cq-resolutions snapshot)
                                       when (some (lambda (fid) (gethash fid kept-fact-ids))
                                                  (cq-resolution-supporting-fact-ids cq))
                                         collect cq))
                       (kept-alignments (loop for al in (snapshot-alignments snapshot)
                                              when (and (gethash (alignment-left-qid al) chosen)
                                                        (gethash (alignment-right-qid al) chosen))
                                                collect al))
                       (kept-derivations (loop for d in (snapshot-derivations snapshot)
                                               when (or (some (lambda (q) (gethash q chosen)) (derivation-source-qids d))
                                                        (some (lambda (q) (gethash q chosen)) (derivation-target-qids d)))
                                                 collect d))
                       (kept-profile-ids (make-hash-table :test 'equal)))
                  (dolist (d kept-derivations)
                    (setf (gethash (derivation-profile-id d) kept-profile-ids) t))
                  (let ((kept-profiles (loop for pr in (snapshot-profiles snapshot)
                                             when (gethash (synthesis-profile-id pr) kept-profile-ids)
                                               collect pr)))
                    (make-cluster-snapshot :cluster (snapshot-cluster snapshot)
                                           :entities kept-entities
                                           :facts kept-facts
                                           :justifications kept-justs
                                           :schema-cards kept-cards
                                           :predicate-defs kept-pdefs
                                           :anchors kept-anchors
                                           :cq-resolutions kept-cqs
                                           :alignments kept-alignments
                                           :profiles kept-profiles
                                           :derivations kept-derivations
                                           :rules (copy-list (snapshot-rules snapshot))))))))))))

(defun trivial-source-detail-p (detail fact)
  "True when DETAIL is NIL or duplicates only FACT's own source_ref/asserted_by/anchor_ids."
  (or (null detail)
      (and (hash-table-p detail)
           (not (eq t (gethash "disabled" detail)))
           (let ((ok t))
             (maphash
              (lambda (k v)
                (cond ((string= k "source_ref")
                       (unless (equal v (and fact (fact-source-ref fact)))
                         (setf ok nil)))
                      ((string= k "asserted_by")
                       (unless (equal v (and fact (fact-asserted-by fact)))
                         (setf ok nil)))
                      ((string= k "anchor_ids")
                       (let* ((a (if (or (vectorp v) (listp v)) (coerce v 'list) nil))
                              (fa (and fact (fact-anchor-ids fact)))
                              (sa (sort (remove-duplicates (copy-list a) :test #'string=) #'string<))
                              (sfa (sort (remove-duplicates (copy-list fa) :test #'string=) #'string<)))
                         (unless (equal sa sfa) (setf ok nil))))
                      (t (setf ok nil))))
              detail)
             ok))))

(defun trivial-source-justification-p (justification fact fact-justifications)
  "True when JUSTIFICATION is a trivial 1:1 0-antecedent enabled :source justification."
  (and (= 1 (length fact-justifications))
       (eq (justification-support justification) :source)
       (null (justification-antecedents justification))
       (null (justification-out-antecedents justification))
       (null (justification-rule-name justification))
       (not (justification-disabled-p justification))
       (trivial-source-detail-p (justification-detail justification) fact)))

(defun filter-snapshot-justifications (snapshot mode)
  "Apply justifications mode (:true, :false, :auto). Returns (values filtered-snapshot inlined-table)."
  (ecase mode
    (:true (values snapshot nil))
    (:false (values (copy-snapshot-with snapshot :justifications '()) nil))
    (:auto
     (let ((facts-by-id (make-hash-table :test 'equal :size (max 16 (length (snapshot-facts snapshot)))))
           (justs-by-fact (make-hash-table :test 'equal))
           (inlined (make-hash-table :test 'equal))
           (kept '()))
       (dolist (f (snapshot-facts snapshot))
         (setf (gethash (fact-id f) facts-by-id) f))
       (dolist (j (snapshot-justifications snapshot))
         (push j (gethash (justification-fact-id j) justs-by-fact)))
       (dolist (j (snapshot-justifications snapshot))
         (let* ((fid (justification-fact-id j))
                (fact (gethash fid facts-by-id))
                (jlist (gethash fid justs-by-fact)))
           (if (and fact (trivial-source-justification-p j fact jlist))
               (setf (gethash fid inlined) j)
               (push j kept))))
       (values (copy-snapshot-with snapshot :justifications (nreverse kept))
               inlined)))))

(defun build-anchor-batches (facts)
  "Deduplicate non-empty anchor_id arrays across FACTS into deterministic batches.
Returns (values batches fact-to-batch-hash) where BATCHES is a list of (batch-key . sorted-anchor-ids)."
  (let ((tuple-to-key (make-hash-table :test 'equal))
        (key-to-aids (make-hash-table :test 'equal))
        (fact-to-key (make-hash-table :test 'equal))
        (batches '())
        (counter 0))
    (dolist (f (stable-sort (copy-list facts) #'string< :key #'fact-id))
      (let ((aids (fact-anchor-ids f)))
        (when aids
          (let* ((dedup (sort (remove-duplicates (copy-list aids) :test #'string=) #'string<))
                 (sig (format nil "~{~A~^|~}" dedup))
                 (bkey (gethash sig tuple-to-key)))
            (unless bkey
              (let ((hash12 (subseq (remove #\- (make-uuid-v5 sig)) 0 12)))
                (setf bkey (format nil "batch-~3,'0D-~D-~A" (incf counter) (length dedup) hash12)
                      (gethash sig tuple-to-key) bkey
                      (gethash bkey key-to-aids) dedup)
                (push (cons bkey dedup) batches)))
            (setf (gethash (fact-id f) fact-to-key) bkey)))))
    (values (nreverse batches) fact-to-key)))

(defun strip-snapshot-anchors (snapshot)
  (let ((stripped-facts
          (mapcar (lambda (f)
                    (if (fact-anchor-ids f)
                        (let ((copy (allocate-instance (class-of f))))
                          (dolist (field (record-spec-fields (record-spec-for f)) copy)
                            (let ((slot (field-slot field)))
                              (setf (slot-value copy slot)
                                    (if (eq slot 'anchor-ids) nil (slot-value f slot))))))
                        f))
                  (snapshot-facts snapshot))))
    (copy-snapshot-with snapshot :facts stripped-facts :anchors '())))

(defun resolve-justifications-mode (justifications include-justifications include-justifications-p)
  (cond (justifications (check-vocab 'export-justifications-mode justifications :field "justifications"))
        (include-justifications-p (if include-justifications :true :false))
        (t :true)))

(defun prepare-export-snapshot (snapshot
                                &key (include-justifications t include-justifications-p)
                                     status encoding subgraph (hops 0) (closed t)
                                     since-revision dedup-anchors justifications
                                     (default-status :all)
                                     (default-encoding :utf8)
                                     (default-dedup-anchors :inline)
                                     (apply-lossy-transform t))
  "Apply shared export query filters to SNAPSHOT.
Returns (values prepared-snapshot metadata-plist)."
  (let* ((eff-status (check-vocab 'export-status (or status default-status) :field "status"))
         (eff-encoding (check-vocab 'export-encoding (or encoding default-encoding) :field "encoding"))
         (eff-anchors (check-vocab 'export-anchor-mode (or dedup-anchors default-dedup-anchors)
                                   :field "dedup_anchors"))
         (eff-justs (resolve-justifications-mode justifications include-justifications
                                                 include-justifications-p))
         (snap snapshot)
         (retracted-ids '())
         (inlined-justs nil)
         (anchor-batches nil)
         (fact-to-batch nil))
    (when since-revision
      (setf snap (filter-snapshot-since-revision snap since-revision :events *export-events*)))
    (multiple-value-setq (snap retracted-ids)
      (filter-snapshot-status snap eff-status))
    (when subgraph
      (setf snap (filter-snapshot-subgraph snap subgraph :hops (or hops 0) :closed closed)))
    (multiple-value-setq (snap inlined-justs)
      (filter-snapshot-justifications snap eff-justs))
    (ecase eff-anchors
      (:inline nil)
      (:omit (setf snap (strip-snapshot-anchors snap)))
      (:batches (multiple-value-setq (anchor-batches fact-to-batch)
                  (build-anchor-batches (snapshot-facts snap)))))
    (when (and apply-lossy-transform (eq eff-encoding :ascii-lossy))
      (setf snap (transform-snapshot-strings snap :ascii-lossy)))
    (values snap
            (list :status eff-status
                  :encoding eff-encoding
                  :dedup-anchors eff-anchors
                  :justifications eff-justs
                  :retracted-ids retracted-ids
                  :inlined-justifications inlined-justs
                  :anchor-batches anchor-batches
                  :fact-to-batch fact-to-batch))))

;;; JSONL export & import

(defun record-line (record)
  (with-output-to-string (out)
    (write-record-json record out :include-record-type t)))

(defun write-record-line (record stream)
  (write-record-json record stream :include-record-type t)
  (write-char #\Newline stream))

(defun write-batched-fact-line (fact batch-key stream)
  (let ((obj (record->json fact)))
    (setf (gethash "record" obj) "fact")
    (when batch-key
      (setf (gethash "anchor_ids" obj) #()
            (gethash "anchor_batch" obj) batch-key))
    (write-json obj stream)
    (write-char #\Newline stream)))

(defun write-anchor-batch-line (batch-key anchor-ids stream)
  (write-json (json-object "record" "anchor-batch"
                           "id" batch-key
                           "anchor_ids" (coerce anchor-ids 'vector))
              stream)
  (write-char #\Newline stream))

(defun snapshot->jsonl (snapshot stream
                        &key (include-justifications t include-justifications-p)
                             status encoding subgraph (hops 0) (closed t)
                             since-revision dedup-anchors justifications)
  "One canonical JSON object per line: the cluster first, then records in
+SNAPSHOT-RECORD-SLOTS+ order, each group sorted by key. Byte-identical for equal snapshots."
  (multiple-value-bind (prepared meta)
      (apply #'prepare-export-snapshot snapshot
             :status status :encoding encoding
             :subgraph subgraph :hops hops :closed closed
             :since-revision since-revision
             :dedup-anchors dedup-anchors :justifications justifications
             :default-status :all :default-encoding :utf8 :default-dedup-anchors :inline
             (when include-justifications-p
               (list :include-justifications include-justifications)))
    (let* ((eff-encoding (getf meta :encoding))
           (eff-anchors (getf meta :dedup-anchors))
           (anchor-batches (getf meta :anchor-batches))
           (fact-to-batch (getf meta :fact-to-batch))
           (*json-escape-non-ascii* (eq eff-encoding :ascii-json-escape)))
      (write-record-line (snapshot-cluster prepared) stream)
      (loop for (class-name . slot) in +snapshot-record-slots+
            do (dolist (record (stable-sort (copy-list (slot-value prepared slot))
                                            #'string< :key #'record-sort-key))
                 (if (and (eq class-name 'fact) (eq eff-anchors :batches))
                     (write-batched-fact-line record
                                              (and fact-to-batch (gethash (fact-id record) fact-to-batch))
                                              stream)
                     (write-record-line record stream)))
               (when (and (eq class-name 'source-anchor) (eq eff-anchors :batches) anchor-batches)
                 (loop for (bkey . aids) in anchor-batches
                       do (write-anchor-batch-line bkey aids stream))))))
  snapshot)

(defun snapshot->jsonl-string (snapshot &rest args
                               &key (include-justifications t) status encoding
                                    subgraph hops closed since-revision
                                    dedup-anchors justifications)
  (declare (ignore include-justifications status encoding subgraph hops closed
                   since-revision dedup-anchors justifications))
  (with-output-to-string (out)
    (apply #'snapshot->jsonl snapshot out args)))

(defmethod write-snapshot ((format (eql :jsonl)) snapshot stream
                           &key (include-justifications t include-justifications-p)
                                status encoding subgraph (hops 0) (closed t)
                                since-revision dedup-anchors justifications
                                profile mode tms)
  (declare (ignore profile mode tms))
  (apply #'snapshot->jsonl snapshot stream
         :status status :encoding encoding
         :subgraph subgraph :hops hops :closed closed
         :since-revision since-revision
         :dedup-anchors dedup-anchors :justifications justifications
         (when include-justifications-p
           (list :include-justifications include-justifications))))

(defun jsonl->snapshot (source)
  "Read a SNAPSHOT->JSONL export from a stream or string. Supports anchor-batch records."
  (if (stringp source)
      (with-input-from-string (in source) (jsonl->snapshot in))
      (let ((cluster nil)
            (groups (make-hash-table :test 'eq))
            (batches (make-hash-table :test 'equal))
            (batched-facts '()))
        (loop for line = (read-line source nil)
              while line
              unless (string= (string-trim '(#\Space #\Tab #\Return) line) "")
                do (let* ((json (parse-json line))
                          (wire-rec (gethash "record" json)))
                     (cond
                       ((equal wire-rec "anchor-batch")
                        (let ((bid (gethash "id" json))
                              (aids (gethash "anchor_ids" json)))
                          (unless (and (stringp bid) (or (vectorp aids) (listp aids)))
                            (invalid "anchor-batch" "anchor-batch requires string id and anchor_ids array."))
                          (setf (gethash bid batches)
                                (map 'list (lambda (a) (check-uuid a :field "anchor_ids")) aids))))
                       (t
                        (let* ((spec (record-spec-by-wire-name wire-rec))
                               (class-name (record-spec-name spec)))
                          (remhash "record" json)
                          (cond ((eq class-name 'cluster)
                                 (when cluster
                                   (invalid "record" "Export contains two cluster lines."))
                                 (setf cluster (json->cluster json)))
                                ((assoc class-name +snapshot-record-slots+)
                                 (let ((batch-key (when (eq class-name 'fact)
                                                    (prog1 (gethash "anchor_batch" json)
                                                      (remhash "anchor_batch" json)))))
                                   (let ((rec (json->record class-name json)))
                                     (when (and batch-key (not (json-null-p batch-key)))
                                       (push (cons rec batch-key) batched-facts))
                                     (push rec (gethash class-name groups)))))
                                (t (invalid "record" "~A records do not belong in a snapshot."
                                            (record-spec-wire-name spec)))))))))
        ;; Resolve any anchor_batch references back onto facts
        (loop for (fact . batch-key) in batched-facts
              do (multiple-value-bind (aids found) (gethash batch-key batches)
                   (unless found
                     (invalid "anchor_batch" "Fact ~A references unknown anchor_batch ~S."
                              (fact-id fact) batch-key))
                   (setf (fact-anchor-ids fact) (copy-list aids))))
        (apply #'make-cluster-snapshot
               :cluster cluster
               (loop for (class-name . slot) in +snapshot-record-slots+
                     append (list (alexandria:make-keyword slot)
                                  (nreverse (gethash class-name groups))))))))

;;; Safe S-expression parser (for Statice logical dumps and Joshua derivation records).
;;; Does not invoke CL:READ, so it is immune to reader macros (#.) and missing packages (SCL, LISP, STATICE-MODEL).

(defun sexp-delimiter-p (c)
  (or (null c) (member c '(#\Space #\Tab #\Newline #\Return #\Page #\( #\) #\" #\;))))

(defun sexp-parse-number (token)
  "Parse integer or float token (including Lisp f/d/s/l/e exponent markers). Returns (values number ok-p)."
  (when (and (plusp (length token))
             (or (digit-char-p (char token 0))
                 (and (> (length token) 1)
                      (member (char token 0) '(#\+ #\- #\.)))))
    ;; Try integer first
    (multiple-value-bind (int pos) (parse-integer token :junk-allowed t)
      (when (and int (= pos (length token)))
        (return-from sexp-parse-number (values int t))))
    ;; Try float (normalize Lisp exponent markers f/F/d/D/s/S/l/L -> e)
    (let* ((norm (with-output-to-string (out)
                   (loop for c across token
                         do (write-char (if (member c '(#\f #\F #\d #\D #\s #\S #\l #\L)) #\e c) out))))
           (has-float-cue (or (find #\. norm) (find #\e norm) (find #\E norm))))
      (when (and has-float-cue
                 (ppcre:scan "^[+-]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$" norm))
        (let ((*read-eval* nil)
              (*read-default-float-format* 'double-float))
          (handler-case
              (multiple-value-bind (num pos) (read-from-string norm)
                (when (and (realp num) (= pos (length norm)))
                  (values num t)))
            (error () (values nil nil))))))))

(defparameter *sexp-known-keywords*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (kw '(:entity :relation-data :version :schema :area :areas :name :domains :types
                  :attributes :unique :index :inverse :no-nulls :read-only :set-of :single-valued
                  :statice-null :derived :subject :predicate :object :rule :rule-name
                  :antecedents :out-antecedents :confidence :source-ref :literal :absent
                  :string :integer :decimal :boolean :date :json
                  :manifest :cluster :entities :active-facts :retracted-filtered :ref
                  :tms :ltms :default :retracted-ids :e :r :s :i :f :b :a))
      (setf (gethash (symbol-name kw) table) kw))
    table)
  "Closed allowlist of keywords recognized by SEXP-PARSE-ATOM without interning untrusted tokens.")

(defun sexp-parse-atom (token)
  (let ((upper (string-upcase token)))
    (cond ((string= upper "T") t)
          ((string= upper "NIL") nil)
          ((string= upper "STATICE-MODEL::THE-NULL-VALUE") :statice-null)
          ((and (> (length token) 1) (char= (char token 0) #\:))
           (let ((name (subseq token 1)))
             (or (gethash (string-upcase name) *sexp-known-keywords*)
                 (list :kw name))))
          (t (multiple-value-bind (num ok) (sexp-parse-number token)
               (if ok num (list :sym token)))))))

(defun read-sexp-forms (source)
  "Safely read all top-level S-expression forms from string or stream SOURCE.
Strings -> string, integers/floats -> number, T -> T, NIL -> NIL, :kw -> keyword,
STATICE-MODEL::THE-NULL-VALUE -> :STATICE-NULL, other symbols -> (:SYM raw-name), lists -> CL list."
  (if (stringp source)
      (with-input-from-string (in source) (read-sexp-forms in))
      (labels ((skip-ws ()
                 (loop for c = (peek-char nil source nil nil)
                       while c
                       do (cond ((member c '(#\Space #\Tab #\Newline #\Return #\Page))
                                 (read-char source))
                                ((char= c #\;)
                                 (loop for ch = (read-char source nil nil)
                                       while (and ch (not (char= ch #\Newline)))))
                                (t (return c)))))
               (read-string-lit ()
                 (read-char source) ; consume opening quote
                 (with-output-to-string (out)
                   (loop for c = (read-char source nil nil)
                         do (cond ((null c)
                                   (invalid "data" "Unterminated string literal in S-expression input."))
                                  ((char= c #\\)
                                   (let ((next (read-char source nil nil)))
                                     (unless next
                                       (invalid "data" "Unterminated escape in string literal."))
                                     (write-char next out)))
                                  ((char= c #\") (return))
                                  (t (write-char c out))))))
               (read-token ()
                 (with-output-to-string (out)
                   (loop for c = (peek-char nil source nil nil)
                         until (sexp-delimiter-p c)
                         do (write-char (read-char source) out))))
               (read-form ()
                 (let ((c (skip-ws)))
                   (cond ((null c) (values nil nil))
                         ((char= c #\))
                          (invalid "data" "Unexpected ')' in S-expression input."))
                         ((char= c #\")
                          (values (read-string-lit) t))
                         ((char= c #\()
                          (read-char source)
                          (let ((items '()))
                            (loop
                              (let ((nc (skip-ws)))
                                (cond ((null nc)
                                       (invalid "data" "Unterminated '(' in S-expression input."))
                                      ((char= nc #\))
                                       (read-char source)
                                       (return (values (nreverse items) t)))
                                      (t (multiple-value-bind (item ok) (read-form)
                                           (unless ok
                                             (invalid "data" "Unexpected EOF inside list."))
                                           (push item items))))))))
                         (t
                          (let ((tok (read-token)))
                            (values (sexp-parse-atom tok) t)))))))
        (loop with forms = '()
              do (multiple-value-bind (form ok) (read-form)
                   (unless ok (return (nreverse forms)))
                   (push form forms))))))
