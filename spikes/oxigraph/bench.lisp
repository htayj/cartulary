;;;; Compare complete, decoded (graph subject predicate object) collections.
(require :asdf)
(asdf:load-system :dexador)
(asdf:load-system :com.inuoe.jzon)

(defparameter *graphs* '("urn:cluster:general:test" "urn:cluster-prov:test"
                         "urn:cluster-work:test" "urn:cartulary:meta"))
(defparameter *query*
  (format nil "SELECT ?g ?s ?p ?o WHERE { VALUES ?g { ~{<~A>~^ ~} } GRAPH ?g { ?s ?p ?o } }"
          *graphs*))

(defun json-term (binding)
  (let ((kind (gethash "type" binding))
        (value (gethash "value" binding)))
    (cond ((string= kind "uri") value)
          ((string= kind "literal")
           (list :literal value (gethash "datatype" binding) (gethash "xml:lang" binding)))
          ((string= kind "triple")
           (list :triple (json-term (gethash "subject" value))
                 (json-term (gethash "predicate" value)) (json-term (gethash "object" value))))
          (t (error "Unexpected term ~A" kind)))))

(defun json-load (base)
  (let* ((body (dex:post (concatenate 'string base "/query") :content *query*
                         :headers '(("Content-Type" . "application/sparql-query")
                                    ("Accept" . "application/sparql-results+json"))
                         :force-string t))
         (bindings (gethash "bindings" (gethash "results" (com.inuoe.jzon:parse body)))))
    (loop for b across bindings collect
          (loop for key in '("g" "s" "p" "o") collect (json-term (gethash key b))))))

;; Decoder for Oxigraph's line-oriented graph output and the terms in this
;; fixture: absolute IRIs, plain/typed strings and RDF 1.2 triple terms.
;; Fail on unsupported syntax so a fast partial scan cannot pass the benchmark.
(defun parse-graph (body graph)
  (let ((i 0) (end (length body)))
    (labels ((prefixp (token)
               (let ((stop (+ i (length token))))
                 (and (<= stop end) (string= token body :start2 i :end2 stop))))
             (take (token)
               (unless (prefixp token) (error "Expected ~S at ~D" token i))
               (incf i (length token)))
             (through (char)
               (let ((stop (position char body :start i)))
                 (unless stop (error "Missing delimiter ~S" char))
                 (prog1 (subseq body i stop) (setf i (1+ stop)))))
             (iri () (take "<") (through #\>))
             (term ()
               (cond ((prefixp "<<( ")
                      (take "<<( ")
                      (let* ((s (term)) (p (progn (take " ") (iri)))
                             (o (progn (take " ") (term))))
                        (take " )>>") (list :triple s p o)))
                     ((prefixp "<") (iri))
                     ((prefixp "\"")
                      (take "\"")
                      (let ((value (through #\")))
                        (when (find #\\ value) (error "Escaped literal outside fixture grammar"))
                        (list :literal value (when (prefixp "^^") (take "^^") (iri)) nil)))
                     (t (error "Unsupported term at ~D" i)))))
      (loop while (< i end) collect
            (let* ((s (term)) (p (progn (take " ") (iri)))
                   (o (progn (take " ") (term))))
              (take " .") (take (string #\Newline))
              (list graph s p o))))))

(defun graph-load (base)
  (loop for graph in *graphs* append
        (parse-graph
         (dex:get (format nil "~A/store?graph=~A" base graph)
                  :headers '(("Accept" . "application/n-quads")) :force-string t)
         graph)))

(defun monotonic-ns ()
  (multiple-value-bind (sec nsec) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* sec 1000000000) nsec)))

;; Python sends a loopback URL and a format on each line, for a single fixture.
;; Compare every result with the first JSON result outside the timed section.
(let ((reference (make-hash-table :test #'equal)))
  (write-line "READY") (finish-output)
  (loop for base = (read-line *standard-input* nil) while base
        for format = (read-line)
        do (let* ((start (monotonic-ns))
                  (quads (ecase (intern format :keyword)
                           (:JSON (json-load base)) (:NQ (graph-load base))))
                  (elapsed (- (monotonic-ns) start))
                  (seen (make-hash-table :test #'equal)))
             (dolist (q quads)
               (when (gethash q seen) (error "Duplicate quad ~S" q))
               (setf (gethash q seen) t))
             (if (zerop (hash-table-count reference))
                 (setf reference seen)
                 (progn
                   (assert (= (hash-table-count reference) (hash-table-count seen)))
                   (maphash (lambda (q present) (declare (ignore present))
                              (assert (gethash q reference))) seen)))
             (format t "~D ~,6F~%" (length quads)
                     (/ elapsed 1000000d0))
             (finish-output))))
