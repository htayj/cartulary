(in-package #:cartulary.seeders)

(defparameter +hc-0.1.22-sha256+ "52f03b8cf1021043b9a962b3fb891dfc06b1806754ff49ef81d4ef62afdbe6bb")

(defun herdr-core-anchors (&optional (raw (command-text '("hc" "schema" "--json"))))
  "Return the anchors, canonical SHA-256 and full raw artifact. The digest uses
the audit's jq -cS representation, including its final LF."
  (let* ((canonical (with-input-from-string (in raw)
                      (command-text '("jq" "-cS" ".") :input in)))
         (digest (sha256-text canonical))
         (schema (parse-json canonical))
         (version (gethash "version" (gethash "info" schema)))
         (methods (gethash "methods" schema))
         (schemas (gethash "schemas" (gethash "components" schema))))
    (unless (equal "1.3.2" (gethash "openrpc" schema))
      (error "Expected an OpenRPC 1.3.2 schema."))
    (when (and (equal version "0.1.22") (not (equal digest +hc-0.1.22-sha256+)))
      (error "hc 0.1.22 schema SHA-256 mismatch: ~A" digest))
    (values
     (append (loop for method across methods for i from 0
                   for name = (gethash "name" method)
                   collect (anchor (concatenate 'string "rpc:" name) :cli-schema
                                   (format nil "hc-schema:~A#/methods/~D" version i) name))
             (loop for name being the hash-keys of schemas
                   for pointer = (pointer-segment name)
                   collect (anchor (concatenate 'string "schema:" name) :cli-schema
                                   (format nil "hc-schema:~A#/components/schemas/~A" version pointer) name)))
     digest raw)))
