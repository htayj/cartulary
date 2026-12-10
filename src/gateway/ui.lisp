(in-package #:cartulary.gateway)

;;; The review UI is one HTML page whose CSS and JavaScript are assembled from src/gateway/ui/
;;; at compile time and embedded in the FASL, so a deployed image needs no runtime files.
;;; Assembly order: ui/core, ui/lib/<pkg>, ui/views/<id>, ui/boot; each group sorted by path.
;;; Every JS file is wrapped in its own IIFE headed by a path comment so stack traces name it.
;;;
;;; CARTULARY_UI_DIR   re-read assets from that directory on every request (development).
;;; CARTULARY_UI_VIEWS comma-separated view ids; other ui/views/<id>/ assets are left out.
;;;
;;; Editing only a .js/.css file does not recompile this file; the gateway-ui tests compare the
;;; embedded assets with a fresh disk read so a stale FASL fails CI.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ui-forbidden-patterns*
    '("</script" "</style" "innerHTML" "outerHTML" "insertAdjacentHTML" "document.write"
      "eval(" "new Function" "http://" "https://" "//cdn")
    "Substrings no UI asset may contain: they would break inline embedding, bypass the safe DOM
layer, or load code from elsewhere.")

  (defun ui-sorted-files (directory type)
    (sort (remove-if-not (lambda (path) (equal (pathname-type path) type))
                         (and (uiop:directory-exists-p directory) (uiop:directory-files directory)))
          #'string< :key #'namestring))

  (defun ui-sorted-subdirectories (directory)
    (sort (copy-list (and (uiop:directory-exists-p directory) (uiop:subdirectories directory)))
          #'string< :key #'namestring))

  (defun ui-directory-name (directory)
    (car (last (pathname-directory directory))))

  (defun read-ui-assets (root)
    "→ list of (relative-path kind view-id text) for every asset under ROOT, in bundle order.
KIND is :css or :js; VIEW-ID is the ui/views/<id> directory name or NIL."
    (let ((root (uiop:ensure-directory-pathname root))
          (assets '()))
      (labels ((relative (path)
                 (concatenate 'string "ui/" (enough-namestring path root)))
               (collect (path kind &optional view)
                 (when (probe-file path)
                   (push (list (relative path) kind view
                               (uiop:read-file-string path :external-format :utf-8))
                         assets)))
               (group (kind type)
                 (dolist (path (ui-sorted-files (merge-pathnames "core/" root) type))
                   (collect path kind))
                 (dolist (dir (ui-sorted-subdirectories (merge-pathnames "lib/" root)))
                   (dolist (path (ui-sorted-files dir type)) (collect path kind)))
                 (dolist (dir (ui-sorted-subdirectories (merge-pathnames "views/" root)))
                   (let ((view-id (ui-directory-name dir)))
                     (dolist (path (ui-sorted-files dir type))
                       (collect path kind view-id))))
                 (when (eq kind :js)
                   (dolist (path (ui-sorted-files (merge-pathnames "boot/" root) type))
                     (collect path kind)))))
        (group :css "css")
        (group :js "js"))
      (nreverse assets)))

  (defun ui-asset-violations (assets)
    "→ list of (relative-path pattern) for every forbidden substring in ASSETS."
    (loop for (path nil nil text) in assets
          append (loop for pattern in *ui-forbidden-patterns*
                       when (search pattern text) collect (list path pattern))))

  (defun check-ui-assets (assets)
    (alexandria:when-let ((violations (ui-asset-violations assets)))
      (error "UI assets contain forbidden text: ~{~{~A: ~S~}~^; ~}" violations))
    assets)

  (defun ui-compile-root ()
    (merge-pathnames "ui/" (uiop:pathname-directory-pathname
                            (or *compile-file-truename* *load-truename*)))))

(defmacro embedded-ui-assets ()
  `',(check-ui-assets (read-ui-assets (ui-compile-root))))

(defparameter *ui-assets* (check-ui-assets (embedded-ui-assets))
  "Assets read from src/gateway/ui/ when this file was compiled.")

(defun ui-view-allowlist (&optional (value (uiop:getenv "CARTULARY_UI_VIEWS")))
  "→ list of allowed view ids, or :ALL when VALUE is unset or blank."
  (let ((ids (loop for raw in (uiop:split-string (or value "") :separator '(#\,))
                   for id = (string-trim '(#\Space #\Tab #\Newline #\Return) raw)
                   when (plusp (length id)) collect id)))
    (or ids :all)))

(defun select-ui-assets (assets allowlist)
  (if (eq allowlist :all)
      assets
      (remove-if (lambda (asset)
                   (let ((view (third asset)))
                     (and view (not (member view allowlist :test #'string=)))))
                 assets)))

(defun assemble-ui-bundle (assets)
  "→ (values css js) for ASSETS."
  (values
   (with-output-to-string (out)
     (loop for (path kind nil text) in assets
           when (eq kind :css) do (format out "/* ~A */~%~A~%" path text)))
   (with-output-to-string (out)
     (loop for (path kind nil text) in assets
           when (eq kind :js) do (format out "/* ~A */~%;(function(){~%~A~%})();~%" path text)))))

(defvar *ui-bundle-cache* nil "(allowlist css js) for the embedded assets.")

(defun current-ui-bundle ()
  "→ (values css js) honouring CARTULARY_UI_DIR and CARTULARY_UI_VIEWS."
  (let ((dev-dir (uiop:getenv "CARTULARY_UI_DIR"))
        (allowlist (ui-view-allowlist)))
    (if (and dev-dir (plusp (length dev-dir)))
        (assemble-ui-bundle
         (select-ui-assets (check-ui-assets (read-ui-assets (uiop:ensure-directory-pathname dev-dir)))
                           allowlist))
        (let ((cache *ui-bundle-cache*))
          (if (and cache (equal (first cache) allowlist))
              (values (second cache) (third cache))
              (multiple-value-bind (css js) (assemble-ui-bundle (select-ui-assets *ui-assets* allowlist))
                (setf *ui-bundle-cache* (list allowlist css js))
                (values css js)))))))

(defun render-ui-page (nonce)
  (multiple-value-bind (css js) (current-ui-bundle)
    (format nil "<!DOCTYPE html>
<html lang=\"en\"><head><meta charset=\"utf-8\">
<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">
<link rel=\"icon\" href=\"data:,\">
<title>Cartulary — Review</title>
<style nonce=\"~A\">~A</style></head>
<body><div id=\"cart\" data-theme=\"neutral\"><header class=\"top\"><div class=\"brand\"><h1>Cartulary</h1><p>Institutional Knowledge &amp; Synthesis Ledger</p></div></header></div>
<script nonce=\"~A\">~A</script></body></html>"
            nonce css nonce js)))

(defun ui-content-security-policy (nonce)
  (format nil "default-src 'none'; script-src 'nonce-~A'; style-src 'nonce-~A'; connect-src 'self'; img-src 'self' data:; base-uri 'none'; form-action 'none'; frame-ancestors 'none'"
          nonce nonce))

(defun serve-ui ()
  (let ((nonce (remove #\- (princ-to-string (uuid:make-v4-uuid)))))
    (setf (hunchentoot:content-type*) "text/html; charset=utf-8"
          (hunchentoot:reply-external-format*) (flex:make-external-format :utf-8 :eol-style :lf)
          (hunchentoot:header-out :cache-control) "no-store"
          (hunchentoot:header-out :x-content-type-options) "nosniff"
          (hunchentoot:header-out :referrer-policy) "no-referrer"
          (hunchentoot:header-out :content-security-policy) (ui-content-security-policy nonce))
    (render-ui-page nonce)))
