(in-package #:cartulary.seeders)

(defun org-headings (text)
  (let ((block nil) (rows nil))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil) for n from 1 while line do
        (cond (block (when (string-equal block (trim-text line)) (setf block nil)))
              ((cl-ppcre:register-groups-bind (kind) ("(?i)^\\s*#\\+begin_(\\w+)" line)
                 (setf block (concatenate 'string "#+end_" kind))))
              (t (cl-ppcre:register-groups-bind (stars title) ("^(\\*+)\\s+(.+)$" line)
                   (push (list (length stars) (trim-text title) n) rows))))))
    (nreverse rows)))

(defun html-entity (entity)
  (let* ((name (subseq entity 1 (1- (length entity))))
         (named (assoc name '(("amp" . "&") ("lt" . "<") ("gt" . ">") ("quot" . "\"")
                               ("apos" . "'") ("nbsp" . " ") ("ndash" . "–") ("mdash" . "—"))
                       :test #'equal)))
    (cond (named (cdr named))
          ((char= (char name 0) #\#)
           (let* ((hex (char-equal (char name 1) #\x))
                  (code (parse-integer name :start (if hex 2 1) :radix (if hex 16 10))))
             (if (< code char-code-limit) (string (code-char code)) entity)))
          (t entity))))

(defun html-headings (text)
  ;; Tokenize tags (including quoted attributes), comments and raw script/style
  ;; blocks. Track original lines while collecting text inside h1 through h6.
  (let ((pattern "(?is)<!--.*?-->|<(script|style)\\b[^>]*>.*?</\\1\\s*>|<(?:\"[^\"]*\"|'[^']*'|[^'\">])*>|[^<]+|<")
        (level nil) (id nil) (start nil) (line 1) (parts nil) (rows nil))
    (cl-ppcre:do-matches (a b pattern text)
      (let ((token (subseq text a b)))
        (cond ((cl-ppcre:register-groups-bind (digit) ("(?i)^<h([1-6])(?:\\s|>)" token)
                 (setf level (parse-integer digit) start line parts nil
                       id (cl-ppcre:register-groups-bind (double single bare)
                              ("(?i)\\sid\\s*=\\s*(?:\"([^\"]*)\"|'([^']*)'|([^\\s>]+))" token)
                            (or double single bare)))
                 t))
              ((and level (string-equal token (format nil "</h~D>" level)))
               (let* ((raw (format nil "~{~A~}" (nreverse parts)))
                      (decoded (cl-ppcre:regex-replace-all
                                "&(?:[A-Za-z]+|#[0-9]+|#[xX][0-9A-Fa-f]+);" raw
                                #'html-entity :simple-calls t))
                      (title (trim-text (cl-ppcre:regex-replace-all "\\s+" decoded " "))))
                 (when (plusp (length title)) (push (list level title start id) rows)))
               (setf level nil parts nil))
              ((and level (char/= (char token 0) #\<)) (push token parts)))
        (incf line (count #\Newline token))))
    (nreverse rows)))

(defun clim-manual-anchors (path)
  (let ((name (string-downcase (file-namestring path))))
    (cond ((cl-ppcre:scan "\\.(texi|texinfo)(\\.in)?$" name) (texinfo-anchors path))
          (t
           (let* ((text (manual-text path))
                  (digest (sha256-text text))
                  (headings (cond ((uiop:string-suffix-p name ".org") (org-headings text))
                                  ((cl-ppcre:scan "\\.html?$" name) (html-headings text))
                                  (t (error "Unknown CLIM spec format for ~A." path))))
                  (parents nil))
             (loop for (level title line id) in headings
                   do (setf parents (append (remove-if (lambda (entry) (>= (car entry) level)) parents)
                                            (list (cons level title))))
                   collect (section-anchor "clim" path digest line
                                           (if id (list id) (mapcar #'cdr parents)) title)))))))

(defun clim-spec-anchors (paths &key repository (system "clim") (package "CLIM") (revision "HEAD"))
  (append (mapcan #'clim-manual-anchors (uiop:ensure-list paths))
          (when repository
            (asdf-anchors repository :system system :clim-package package :revision revision))))
