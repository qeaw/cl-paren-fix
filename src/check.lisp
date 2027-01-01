;;;; check.lisp — paren checker + editor hook + auto-repair layer for check failures (single in-library implementation).
;;;; CLI:  (cl-paren-fix:main) with the --script argument FILE.lisp|DIR ... or --hook.
;;;; Hook: reads Qoder PostToolUse JSON from stdin; on failure exit 2 + stderr feedback (incl. AUTOFIXED diff).
;;;; Reuses %scan from scan.lisp and fix-text / exact %read-text from fix.lisp; no external dependencies.
(in-package #:cl-paren-fix)

(defparameter *lisp-exts* '("lisp" "asd" "lsp" "cl"))

(defun %line-starts (text)
  (let ((starts (list 0)))
    (loop for i from 0 below (length text)
          when (char= (schar text i) #\Newline) do (push (1+ i) starts))
    (coerce (nreverse starts) 'vector)))

(defun %line-col (starts idx)
  (let ((lo 0) (hi (1- (length starts))))
    (loop while (< lo hi) do
      (let ((mid (ash (+ lo hi 1) -1)))
        (if (<= (aref starts mid) idx) (setf lo mid) (setf hi (1- mid)))))
    (values (1+ lo) (1+ (- idx (aref starts lo))))))

(defun %snippet (text starts ln)
  (let* ((from (aref starts (1- ln)))
         (to (if (< ln (length starts)) (1- (aref starts ln)) (length text)))
         (line (string-trim '(#\Space #\Tab #\Return) (subseq text from to))))
    (if (> (length line) 100) (concatenate 'string (subseq line 0 100) "...") line)))

(defun %kind-label (kind)
  (ecase kind
    (:extra "extra ')'")
    (:unclosed "unclosed '(' (still open at end of file; innermost first)")
    (:string "unterminated string (missing closing double quote)")
    (:block "unterminated block comment #| (missing |#)")
    (:bar "unterminated vertical-bar symbol |")
    (:dot "illegal dot context (orphan dot / multiple dots at one level / no element before the dot / no element or more than one element after the dot)")
    (:label "#n# references an undefined #n= label (label scope is limited to the same top-level form)")
    (:read "host reader failed (missing package / missing read macro / bad number syntax, etc.)")
    (:arity "argument count violates this operator's contract")
    (:lambda-list "illegal lambda list (parameter shape / keyword order / duplicate names / unbindable symbol)")
    (:binding "illegal binding list or clause shape")
    (:shape "illegal form structure")))

(defun format-errors (path text errors &optional (header "LISP-PAREN-FAIL"))
  "Format scan errors as multi-line feedback text (with line:col and code snippet). HEADER sets the first-line marker.
First-two-layer errors are (kind . index); third-layer (scan-forms) errors are (kind index detail),
with the extra detail printed on its own line. Both shapes may be mixed in the same list."
  (let ((starts (%line-starts text)))
    (with-output-to-string (o)
      (format o "~a ~a~%" header path)
      (dolist (e errors)
        (let ((idx (if (consp (cdr e)) (second e) (cdr e)))
              (detail (and (consp (cdr e)) (third e))))
          (multiple-value-bind (ln col) (%line-col starts idx)
            (format o "  ~a @ ~d:~d  | ~a~%"
                    (%kind-label (car e)) ln col (%snippet text starts ln))
            (when detail (format o "      → ~a~%" detail))))))))

(defun %read-normalized (path)
  (with-open-file (s path :direction :input :external-format :utf-8)
    (with-output-to-string (o)
      (loop for line = (read-line s nil nil) while line do (write-line line o)))))

(defun %write-exact (path text)
  (with-open-file (s path :direction :output :external-format :utf-8
                        :if-exists :supersede :if-does-not-exist :create)
    (write-string text s)))

(defun %split-lines (text)
  (let ((lines nil) (start 0))
    (loop for i from 0 below (length text) do
      (when (char= (schar text i) #\Newline)
        (push (string-trim '(#\Return) (subseq text start i)) lines)
        (setf start (1+ i))))
    (when (< start (length text))
      (push (string-trim '(#\Return) (subseq text start)) lines))
    (nreverse lines)))

(defun %clip (s)
  (if (> (length s) 120) (concatenate 'string (subseq s 0 120) "...") s))

(defun %diff-lines (orig fixed)
  "Paren insertions/deletions do not change line structure; emit an aligned line-by-line -/+ diff."
  (let ((a (%split-lines orig)) (b (%split-lines fixed))
        (o (make-string-output-stream)))
    (when (/= (length a) (length b))
      (format o "  (line count changed; review the whole file)~%"))
    (loop for x in a for y in b for n from 1 do
      (unless (string= x y)
        (format o "  @line ~d:~%    - ~a~%    + ~a~%" n (%clip x) (%clip y))))
    (get-output-stream-string o)))

(defun lisp-file-p (path)
  "Whether the path's extension belongs to a Lisp source file (lisp/asd/lsp/cl)."
  (member (string-downcase (or (pathname-type path) "")) *lisp-exts* :test #'string=))

(defun %dir-p (a)
  (let ((tru (probe-file a)))
    (and tru (null (pathname-name tru)) (null (pathname-type tru)))))

(defun %dir-lisp-files (dir)
  (loop for ext in *lisp-exts*
        append (directory (merge-pathnames (concatenate 'string "*." ext) dir))))

(defun %subdirs (dir)
  (directory (merge-pathnames "*/" dir)))

(defun %collect (args)
  (let ((paths nil))
    (dolist (a args)
      (if (%dir-p a)
          (labels ((walk (d)
                     (dolist (f (%dir-lisp-files d)) (push (namestring f) paths))
                     (dolist (sub (%subdirs d)) (walk sub))))
            (walk (probe-file a)))
          (push a paths)))
    (nreverse paths)))

(defun check-file (path &key forms)
  "Read the file (newline-normalized) and scan; return (values errors text).
errors covers two layers: paren/string/comment closure (%scan) + read syntax (%scan-syntax).
:forms t additionally appends third-layer form-syntax contract errors (opt-in, off by default);
forms are only read when the first two layers are clean — reading unbalanced text always fails,
so appending would only add noise."
  (let ((text (%read-normalized path)))
    (let ((errors (append (%scan text) (%scan-syntax text))))
      (values (if (and forms (null errors))
                  (append errors (scan-forms text))
                  errors)
              text))))

(defun check-and-fix (path &key forms)
  "Return (values status body). status: :ok / :fixed / :fail; body is feedback text (NIL on :ok).
On check failure with paren-only errors, call fix-text to auto-repair, write to disk, then re-check;
if the re-check passes, return :fixed + diff for review;
repair refused / repair failed / re-check failed all keep or restore the original and return :fail.
Read-syntax errors (:dot/:label) follow the same policy as strings/block comments: report-only,
never auto-repair, always :fail.
With :forms t (opt-in, off by default), run the third-layer form-syntax contract once the first two
layers are clean; third-layer errors are likewise report-only, never auto-repaired, returning
:fail + LISP-FORM-FAIL. The default path is byte-for-byte identical to the old version."
  (let* ((orig (%read-text path))
         (errors (%scan orig))
         (syntax (%scan-syntax orig)))
    (cond
      ((and (null errors) (null syntax))
       (let ((form-errs (and forms (scan-forms orig))))
         (if form-errs
             (values :fail
                     (concatenate 'string
                                  (format-errors path orig form-errs "LISP-FORM-FAIL")
                                  "Form-syntax contract errors are not auto-repaired (intent cannot be safely inferred); fix them manually and retry."
                                  '(#\Newline)))
             (values :ok nil))))
      (syntax
       (values :fail
               (concatenate 'string
                            (format-errors path orig syntax "LISP-SYNTAX-FAIL")
                            (if errors (format-errors path orig errors) "")
                            "Read-syntax errors are not auto-repaired (intent cannot be safely inferred); fix them manually and retry."
                            '(#\Newline))))
      (t
       (let ((base (concatenate 'string (format-errors path orig errors)
                                "Fix paren/string/comment closure and retry." '(#\Newline))))
         (multiple-value-bind (fixed changes) (fix-text orig)
           (cond
             ((or (null changes)
                  (some (lambda (c) (or (search "SKIP" c) (search "FAIL" c))) changes))
              (values :fail (concatenate 'string base
                                         "(Auto-repair refused/failed; original preserved.)" '(#\Newline))))
             ((%scan fixed)
              (values :fail (concatenate 'string base
                                         "(Still unbalanced after auto-repair; original preserved.)" '(#\Newline))))
             (t
              (%write-exact path fixed)
              (if (%scan (%read-text path))
                  (progn (%write-exact path orig)
                         (values :fail (concatenate 'string base
                                                    "(Post-write re-check failed; original restored.)" '(#\Newline))))
                  (values :fixed
                          (with-output-to-string (o)
                            (format o "LISP-PAREN-AUTOFIXED ~a~%" path)
                            (format o "  Check failed → cl-paren-fix auto-repair written to disk → re-check passed (parens balanced).~%")
                            (format o "  Edits: ~{~a~^; ~}~%" changes)
                            (format o "  diff (paren insertions/deletions only):~%")
                            (write-string (%diff-lines orig fixed) o)
                            (format o "  Review the diff for semantic intent; a mid-file missing closer only guarantees balance — adjust manually if the structure differs from what you expect.~%"))))))))))))

(defun json-string (json key)
  "Extract the string value for \"key\" from JSON text (single field only, with basic escapes)."
  (let ((pat (concatenate 'string "\"" key "\"")))
    (let ((k (search pat json)))
      (when k
        (let ((i (+ k (length pat))))
          (loop while (and (< i (length json)) (member (schar json i) '(#\Space #\Tab #\Newline #\Return))) do (incf i))
          (when (and (< i (length json)) (char= (schar json i) #\:))
            (incf i)
            (loop while (and (< i (length json)) (member (schar json i) '(#\Space #\Tab #\Newline #\Return))) do (incf i))
            (when (and (< i (length json)) (char= (schar json i) #\"))
              (incf i)
              (with-output-to-string (o)
                (loop while (< i (length json)) do
                  (let ((c (schar json i)))
                    (cond
                      ((char= c #\\)
                       (incf i)
                       (when (< i (length json))
                         (let ((e (schar json i)))
                           (case e
                             (#\" (write-char #\" o)) (#\\ (write-char #\\ o))
                             (#\/ (write-char #\/ o)) (#\b (write-char #\Backspace o))
                             (#\f (write-char #\Page o)) (#\n (write-char #\Newline o))
                             (#\r (write-char #\Return o)) (#\t (write-char #\Tab o))
                             (#\u (when (<= (+ i 4) (length json))
                                    (let ((hex (subseq json (1+ i) (+ i 5))))
                                      (write-char (code-char (parse-integer hex :radix 16)) o)
                                      (incf i 4))))
                             (t (write-char e o))))
                         (incf i)))
                      ((char= c #\") (return))
                      (t (write-char c o) (incf i)))))))))))))

(defun %stdin-string ()
  (with-output-to-string (o)
    (loop for l = (read-line *standard-input* nil nil) while l do (write-line l o))))

(defun %exit (code)
  (finish-output)
  #+sbcl (sb-ext:exit :code code)
  #+lispworks (lw:quit)
  #-(or sbcl lispworks) (quit))

(defun %hook ()
  (handler-case
      (let* ((json (%stdin-string))
             (path (or (json-string json "file_path") (json-string json "filePath"))))
        (when (and path (lisp-file-p path))
          (multiple-value-bind (status body) (check-and-fix path)
            (unless (eq status :ok)
              (write-string body *error-output*)
              (%exit 2))))
        (%exit 0))
    (error () (%exit 0))))

(defun %cli (args)
  (let* ((forms (and (member "--forms" args :test #'string=) t))
         (paths (%collect (remove "--forms" args :test #'string=))))
    (when (null paths)
      (format t "usage: cl-paren-fix [--hook] [--forms] FILE.lisp|DIR ...~%")
      (%exit 1))
    (let ((failed 0) (checked 0))
      (dolist (p paths)
        (handler-case
            (multiple-value-bind (errors text) (check-file p :forms forms)
              (incf checked)
              (cond (errors
                     (incf failed)
                     ;; Third-layer errors are three-element lists (kind index detail); the first two layers are dotted pairs.
                     ;; check-file only appends the third layer when the first two are clean, so the shapes never mix.
                     (write-string
                      (format-errors p text errors
                                     (if (consp (cdr (first errors)))
                                         "LISP-FORM-FAIL"
                                         "LISP-PAREN-FAIL"))))
                    (t (format t "OK ~a~%" p))))
          (error (e) (format t "SKIP ~a: ~a~%" p e))))
      (format t "== ~d files checked, ~d failed~a ==~%" checked failed
              (if forms " (incl. third-layer form contract)" ""))
      (%exit (if (zerop failed) 0 1)))))

(defun %user-args ()
  #+sbcl (cdr sb-ext:*posix-argv*)
  #+lispworks (cdr system:*line-arguments-list*)
  #-(or sbcl lispworks) nil)

(defun main ()
  "CLI/hook entry: --hook runs the hook; otherwise check the FILE/DIR arguments."
  (let ((args (%user-args)))
    (if (member "--hook" args :test #'string=)
        (%hook)
        (%cli args))))