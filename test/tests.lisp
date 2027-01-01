;;;; tests.lisp — cl-paren-fix regression tests. Run: (cl-paren-fix-test:run-tests) → failure count.
;;;; Or via ASDF: (asdf:test-system :cl-paren-fix). No top-level quit (hot-reload safe).
(defpackage #:cl-paren-fix-test
  (:use #:cl)
  (:import-from #:cl-paren-fix #:scan #:scan-syntax #:balanced-p #:fix-text)
  (:export #:run-tests))
(in-package #:cl-paren-fix-test)

(defparameter *pass* 0)
(defparameter *fail* 0)

(defun %ck (label ok)
  (if ok
      (progn (incf *pass*) (format t "~&PASS  ~A~%" label))
      (progn (incf *fail*) (format t "~&FAIL  ~A~%" label))))

(defun %read (path)
  (with-open-file (s path :direction :input :external-format :utf-8)
    (with-output-to-string (o)
      (let ((buf (make-string 4096)))
        (loop for n = (read-sequence buf s) while (plusp n)
              do (write-string buf o :end n))))))

(defun %skeleton (text) (remove #\( (remove #\) text)))

;;; Structural fingerprint: the offset sequence of real paren events relative to the "whitespace-collapsed skeleton".
;;; Repair only inserts/deletes parens ⇒ skeleton unchanged, so fingerprint equality = structural restoration
;;; (the balance gate cannot catch "balanced but structurally wrong").
(defun %struct-key (text)
  (multiple-value-bind (events lines nlines) (cl-paren-fix::%tokenize text)
    (declare (ignore lines nlines))
    (let ((mask (make-hash-table :test 'eql)) (n 0) (ws nil) (keys nil))
      (dolist (e events) (setf (gethash (second e) mask) (first e)))
      (loop for i from 0 below (length text) do
        (let ((c (schar text i)) (k (gethash i mask)))
          (cond (k (when ws (incf n) (setf ws nil)) (push (cons n k) keys))
                ((member c '(#\Space #\Tab #\Newline #\Return)) (setf ws t))
                (t (when ws (incf n) (setf ws nil)) (incf n)))))
      (nreverse keys))))

(defun %last-closer (text)
  (multiple-value-bind (events lines nlines) (cl-paren-fix::%tokenize text)
    (declare (ignore lines nlines))
    (let ((last nil))
      (dolist (e events) (when (eq (first e) :close) (setf last (second e))))
      last)))

(defun %del-at (text idx) (concatenate 'string (subseq text 0 idx) (subseq text (1+ idx))))
(defun %add-after (text idx) (concatenate 'string (subseq text 0 (1+ idx)) ")" (subseq text (1+ idx))))

(defun %expect (label input expected)
  (let ((fixed (fix-text input)))
    (%ck label (and (string= fixed expected) (balanced-p fixed)))))

(defun %synthetic ()
  (format t "~&--- Synthetic exact-match cases ---~%")
  (%expect "missing defun trailing closer"
           "(defun foo (x)
  (+ x 1)
"
           "(defun foo (x)
  (+ x 1))
")
  (%expect "extra trailing closer deleted" "(+ 1 2))" "(+ 1 2)")
  (%expect "balanced text untouched"
           "(defun foo (x)
  (+ x 1))
"
           "(defun foo (x)
  (+ x 1))
")
  (%expect "parens inside string ignored"
           "(defun f ()
  \"(a(b)c)\")
"
           "(defun f ()
  \"(a(b)c)\")
")
  (%expect "character literals #\\( #\\) ignored" "(list #\\( #\\))" "(list #\\( #\\))")
  (%expect "parens inside block comment ignored"
           "#| (foo |#
(+ 1 2)
"
           "#| (foo |#
(+ 1 2)
")
  (%expect "closer inserted before trailing comment"
           "(defun f ()
  (+ 1 2) ; note
"
           "(defun f ()
  (+ 1 2)) ; note
")
  (%expect "nested missing outer closer inserted at EOF"
           "(defun f ()
  (let ((x 1))
    (+ x 1))
"
           "(defun f ()
  (let ((x 1))
    (+ x 1)))
")
  (%expect "vector literal #(...) balanced"
           "(let ((m #(1 2 3)))
  m)
"
           "(let ((m #(1 2 3)))
  m)
")
  ;; String errors: repair refused
  (let ((bad "(defun f ()
  \"unterminated)
"))
    (multiple-value-bind (fixed changes) (fix-text bad)
      (%ck "unterminated string: repair refused (original returned)"
           (and (string= fixed bad) (some (lambda (c) (search "SKIP" c)) changes))))))

(defun %corpus ()
  (format t "~&--- Mutation tests on the library's own source ---~%")
  (let ((files (append (directory (merge-pathnames "src/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "examples/*.lisp" (asdf:system-source-directory :cl-paren-fix))))))
    (dolist (f files)
      (let* ((path (namestring f)) (name (file-namestring f)) (text (%read path)))
        (if (not (balanced-p text))
            (%ck (format nil "original balanced ~A" name) nil)
            (progn
              (multiple-value-bind (fixed changes) (fix-text text)
                (%ck (format nil "B balanced untouched ~A" name) (and (string= fixed text) (null changes))))
              (let ((idx (%last-closer text)))
                (when idx
                  (let* ((broken (%del-at text idx)) (fixed (fix-text broken)))
                    (%ck (format nil "C delete trailing closer, exact restoration ~A" name)
                         (and (not (balanced-p broken)) (string= fixed text)
                              (balanced-p fixed) (string= (%skeleton fixed) (%skeleton text)))))
                  (let* ((broken (%add-after text idx)) (fixed (fix-text broken)))
                    (%ck (format nil "D add trailing closer, exact restoration ~A" name)
                         (and (not (balanced-p broken)) (string= fixed text)
                              (balanced-p fixed) (string= (%skeleton fixed) (%skeleton text)))))))))))))

(defun %midfile ()
  (format t "~&--- Mid-file missing closer / dedent exact cases ---~%")
  ;; 2026-12-31 observed defect: unclosed lambda → trades gets absorbed into the lambda body.
  ;; The old strategy appended ')' at EOF (balanced but structurally wrong); dedent must insert at the defect site.
  (%expect "mid-file lambda missing closer → inserted at the defect site"
           "(let* ((a 1)
       (b (remove-if-not (lambda (r) (and (>= r a)
                                          (< r 10))
                         trades))
       (c 2))
  (list a b c))
"
           "(let* ((a 1)
       (b (remove-if-not (lambda (r) (and (>= r a)
                                          (< r 10)))
                         trades))
       (c 2))
  (list a b c))
")
  (%expect "mid-file missing closer + following top-level defun → must not insert at EOF"
           "(let* ((a 1)
       (b (remove-if-not (lambda (r) (and (>= r a)
                                          (< r 10))
                         trades))
       (c 2))
  (list a b c))

(defun g (y)
  (+ y 1))
"
           "(let* ((a 1)
       (b (remove-if-not (lambda (r) (and (>= r a)
                                          (< r 10)))
                         trades))
       (c 2))
  (list a b c))

(defun g (y)
  (+ y 1))
")
  ;; Same-column-aligned binding continuations are not a dedent boundary: closing early would absorb
  ;; the EOF gap in place, dropping (b 2) out of the let* and making (+ a b) an orphan top-level form
  ;; → the double guard must fall back to pure top-level candidates.
  (%expect "same-column binding continuation + missing closer at end → exact restoration"
           "(defun f (x)
  (+ x 1))

(let* ((a 1)
      (b 2))
  (+ a b)
"
           "(defun f (x)
  (+ x 1))

(let* ((a 1)
      (b 2))
  (+ a b))
")
  (%expect "lambda argument continuation missing trailing closer → exact restoration"
           "(defun sort-by-first (xs)
  (sort (copy-list xs)
        (lambda (x y) (< (first x) (first y))))
"
           "(defun sort-by-first (xs)
  (sort (copy-list xs)
        (lambda (x y) (< (first x) (first y)))))
")
  (%expect "same-column aligned bindings balanced untouched"
           "(let* ((a 1)
      (b 2))
  (+ a b))
"
           "(let* ((a 1)
      (b 2))
  (+ a b))
"))

(defun %mid-mutation ()
  (format t "~&--- Mid-file closer mutations (structural restoration rate + must not lose to pure top-level strategy) ---~%")
  (let ((files (append (directory (merge-pathnames "src/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "examples/*.lisp" (asdf:system-source-directory :cl-paren-fix)))))
        (tot 0) (restored 0))
    (dolist (f files)
      (let* ((path (namestring f)) (name (file-namestring f)) (text (%read path)))
        (when (balanced-p text)
          (let* ((closers (loop for e in (cl-paren-fix::%tokenize text)
                                when (eq (first e) :close) collect (second e)))
                 (mids (butlast closers))
                 (k (min 12 (length mids)))
                 (key (%struct-key text)))
            (loop for i from 0 below k
                  for idx = (nth (floor (* i (length mids)) k) mids)
                  do (let* ((broken (%del-at text idx))
                            (fixed (fix-text broken)))
                       (incf tot)
                       (when (equal (%struct-key fixed) key) (incf restored))
                       (multiple-value-bind (ev2 ln2 nl2) (cl-paren-fix::%tokenize broken)
                         (declare (ignore nl2))
                         (multiple-value-bind (bi bd) (cl-paren-fix::%repair ev2 ln2 (length ln2) :dedent nil)
                           (let ((base-fixed (cl-paren-fix::%apply-edits broken bi bd)))
                             (%ck (format nil "M mid-file closer deleted ~A@~D balanced+skeleton+no worse than pure top-level" name idx)
                                  (and (balanced-p fixed)
                                       (string= (%skeleton fixed) (%skeleton text))
                                       (or (not (string= base-fixed text))
                                           (string= fixed text)))))))))))))
    (let ((rate (* 100.0d0 (/ restored (max 1 tot)))))
      (format t "~&Mid-file mutations: ~D cases, structurally restored ~D (~,1F%)~%" tot restored rate)
      (%ck (format nil "mid-file structural restoration rate >= 50% (measured ~,1F%)" rate) (>= rate 50.0d0)))))

(defun %syntax ()
  (format t "~&--- Read-syntax layer: dot context / #n= #n# labels ---~%")
  (labels ((sx (text) (mapcar #'car (scan-syntax text)))
           (is (label text kinds) (%ck label (equal (sx text) kinds))))
    ;; Dot context: illegal
    (is "S two dots at one level" "(a . b . c)" '(:dot))
    (is "S top-level orphan dot" "." '(:dot))
    (is "S no element before dot" "( . a)" '(:dot))
    (is "S no element after dot" "(a . )" '(:dot))
    (is "S multiple elements after dot" "(a . b c)" '(:dot))
    (is "S dotted pair inside vector" "#(1 . 2)" '(:dot))
    ;; Dot context: legal / must not false-positive
    (is "S legal dotted pair" "(a . b)" nil)
    (is "S plain list" "(a b c)" nil)
    (is "S floats are not dots" "(1.5 0.5 .5)" nil)
    (is "S dot inside symbol" "(foo.bar cl:*x*)" nil)
    (is "S double dot is a symbol" "(a .. b)" nil)
    (is "S dot inside string" "\".\"" nil)
    (is "S dot inside line comment" "; ." nil)
    (is "S dot inside block comment" "#| . |#" nil)
    (is "S dot character literal" "(list #\\.)" nil)
    (is "S dot inside vertical-bar symbol" "(list |.|)" nil)
    (is "S vector legal" "#(1 2 3)" nil)
    (is "S nested dotted pair" "(let ((a '(1 . 2))) a)" nil)
    (is "S #. not flagged as dot" "#.(+ 1 2)" nil)
    (is "S quote prefix" "'(a . b)" nil)
    (is "S backquote + comma" "`(a ,b . c)" nil)
    ;; Labels
    (is "S undefined reference" "#1#" '(:label))
    (is "S definition only" "#1=(a b)" nil)
    (is "S define then reference within same form" "(#1=(a) #1#)" nil)
    (is "S reference across top-level forms invalid" "#1=(a) #1#" '(:label))
    (is "S reference before definition" "(#1# #1=(a))" '(:label))
    (is "S number mismatch" "#2=(a) #1#" '(:label))
    (is "S array dispatch not flagged" "#2A((1 2) (3 4))" nil)
    (is "S radix/complex dispatch not flagged" "(list #b101 #x1f #o17 #c(1 2))" nil))
  ;; Architectural constraint: the new layer must not change old semantics
  ;; (the repair gate and mutation baselines are all built on the old semantics).
  (%ck "S balanced-p still T on dot errors" (balanced-p "(a . b . c)"))
  (%ck "S scan still NIL on dot errors" (null (scan "(a . b . c)")))
  (%ck "S fix-text leaves dot-error text untouched"
       (string= (fix-text "(a . b . c)") "(a . b . c)"))
  (%ck "S balanced-p still T on label errors" (balanced-p "#1#"))
  ;; The library's own source must have zero read-syntax errors (otherwise the hook would falsely block real development).
  (let ((files (append (directory (merge-pathnames "src/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "examples/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "test/*.lisp" (asdf:system-source-directory :cl-paren-fix))))))
    (dolist (f files)
      (let ((text (%read (namestring f))))
        (%ck (format nil "S library source zero read-syntax errors ~A" (file-namestring f))
             (null (scan-syntax text)))))))

(defun %delims ()
  (format t "~&--- Delimiter dispatch table ---~%")
  (let* ((tbl cl-paren-fix::*delim-table*)
         (spec (append (mapcar #'code-char '(32 9 10 13 12))
                       '(#\' #\` #\, #\( #\) #\" #\| #\; #\# #\\)))
         (want (make-array 128 :element-type 'fixnum :initial-element 0)))
    (dolist (c spec)
      (setf (aref want (char-code c)) 1))
    (%ck "D table is 128 entries (simple-array fixnum 1)"
         (and (= (length tbl) 128) (typep tbl '(simple-array fixnum 1))))
    (%ck "D full-ASCII table values match declared spec char by char"
         (loop for k from 0 below 128 always (= (aref tbl k) (aref want k))))
    (%ck "D %delimiter-p agrees with table (full ASCII)"
         (loop for k from 0 below 128
               always (eq (cl-paren-fix::%delimiter-p (code-char k))
                          (= (aref want k) 1))))
    (%ck "D non-ASCII always NIL = ordinary character"
         (loop for k in '(128 200 955 20013 65533)
               never (cl-paren-fix::%delimiter-p (code-char k))))
    ;; '.' must stay out of the table, otherwise 1.5 / foo.bar would be treated as dot markers.
    (%ck "D #\\. is a constituent character (not in table)" (not (cl-paren-fix::%delimiter-p #\.)))
    ;; Exhaustive over all single ASCII characters; expected values derived independently from the spec (not from the implementation).
    (%ck "D full-ASCII single-char balanced-p matches spec"
         (loop for k from 0 below 128
               for c = (code-char k)
               for expect = (not (member c '(#\( #\) #\" #\|)))
               always (eq (balanced-p (string c)) expect)))
    (%ck "D full-ASCII single-char scan-syntax flags only a lone '.'"
         (loop for k from 0 below 128
               for c = (code-char k)
               for errs = (scan-syntax (string c))
               always (if (char= c #\.)
                          (equal errs '((:dot . 0)))
                          (null errs))))))

(defun %check-hook ()
  (format t "~&--- Check + auto-repair hook layer ---~%")
  (let ((tmp (merge-pathnames "cl-paren-fix-check-tmp.lisp" (uiop:temporary-directory))))
    (flet ((put (s)
             (with-open-file (o tmp :direction :output :if-exists :supersede
                              :external-format :utf-8)
               (write-string s o))))
      (put "(defun a (x)
  (+ x 1)
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "missing closer → :fixed+AUTOFIXED+INSERT"
             (and (eq status :fixed) (search "AUTOFIXED" body) (search "INSERT" body))))
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (declare (ignore body))
        (%ck "idempotent after repair → :ok" (eq status :ok)))
      (put "(+ 1 2))
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "extra closer → :fixed+DELETE" (and (eq status :fixed) (search "DELETE" body))))
      (put "(defun f ()
  \"unterminated)
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "string repair refused → :fail, original preserved"
             (and (eq status :fail) (search "refused" body))))
      (put "(defun f (x)
  (cons x '(a . b . c)))
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "read-syntax error repair refused → :fail + LISP-SYNTAX-FAIL"
             (and (eq status :fail) (search "LISP-SYNTAX-FAIL" body))))
      (%ck "read-syntax error: original unchanged"
           (string= (%read (namestring tmp))
                    "(defun f (x)
  (cons x '(a . b . c)))
"))
      (ignore-errors (delete-file tmp)))))

(defun %forms ()
  (format t "~&--- Third layer: form-syntax contract (opt-in) ---~%")
  (labels ((kinds (text) (mapcar #'first (cl-paren-fix:scan-forms text)))
           (ok (label text) (%ck label (null (cl-paren-fix:scan-forms text))))
           (bad (label text kind) (%ck label (and (member kind (kinds text)) t))))
    ;; Legal: must not false-positive
    (ok "F defun/let basic forms" "(defun foo (x) (+ x 1)) (let ((a 1) (b 2)) (list a b))")
    (ok "F full-section lambda list"
        "(lambda (x &optional (y 2 yp) &rest r &key (k 3) &aux (z 4)) (list x y r k z))")
    (ok "F macro &whole &environment &body"
        "(defmacro m (&whole w &environment e x &body body) (declare (ignore w e)) `(progn ,@body))")
    (ok "F destructuring dotted tail" "(destructuring-bind (a . b) '(1 . 2) (list a b))")
    (ok "F nested destructuring + &key" "(destructuring-bind (a (b c) &key d) x (list a b c d))")
    (ok "F &key keyword pair" "(defmacro m ((a b) &key ((:k var) 1 varp)) `(list ,a ,b ,var))")
    (ok "F do/case/handler-case"
        "(do ((i 0 (1+ i))) ((= i 3) :done) (print i)) (case x (1 :a) ((2 3) :b) (otherwise :c))")
    (ok "F handler-case/restart-case"
        "(handler-case (foo) (error (e) (print e))) (restart-case (foo) (retry () :report \"r\" (bar)))")
    (ok "F with-output-to-string three forms"
        "(with-output-to-string (o) (princ 1 o)) (with-output-to-string (o \"s\") (princ 1 o)) (with-output-to-string (o \"s\" :element-type 'character) (princ 1 o))")
    (ok "F format legal directives" "(format t \"~{~A~^, ~}\" l) (format nil \"~10,2,'0d\" x) (format t \"~:[no~;yes~]\" f)")
    (ok "F eval-when/defstruct/defmethod"
        "(eval-when (:compile-toplevel :load-toplevel :execute) (defun f () 1)) (defstruct (foo (:conc-name f-)) a b) (defmethod f :before ((x integer)) (print x))")
    (ok "F setf function names/places" "(defun (setf foo) (v x) v) (setf (values a b) (values 1 2)) (pushnew 1 xs :test #'equal)")
    (ok "F lambda call, both spellings" "#'(lambda (x) x) ((lambda (x) x) 1)")
    (ok "F docstring + declare" "(defun f (x) \"doc\" (declare (ignore x)) nil)")
    (ok "F loop not descended into" "(loop for i from 1 to 3 do (print i))")
    (ok "F sequential-binding duplicate names legal" "(let* ((a 1) (a 2)) a) (do* ((a 1) (a 2)) ((= a 2)) nil) (prog* ((a 1) (a 2)) nil)")
    (ok "F nested same-name shadowing legal" "(let ((a 1)) (let ((a 2)) a))")
    (ok "F &aux shadowing a parameter legal" "(defun f (a &aux (a 2)) a)")
    (ok "F unknown macro's data arguments passed through" "(define-delimiter-table v (#\\Space #\\Tab #\\Newline))")
    (ok "F legal form inside unknown function's arguments" "(my-fn (if 1 2 3))")
    (ok "F ecase with otherwise not flagged" "(ecase x (1 :a) (otherwise :b))")
    ;; Illegal: must be caught
    (bad "F if too many arguments" "(if 1 2 3 4)" :arity)
    (bad "F setq target not a symbol" "(setq 1 2)" :shape)
    (bad "F let three-element binding" "(let ((a 1 2)) a)" :binding)
    (bad "F keyword as binding name" "(let ((:a 1)) a)" :shape)
    (bad "F let parallel duplicate names" "(let ((a 1) (a 2)) a)" :binding)
    (bad "F do parallel duplicate names" "(do ((a 1) (a 2)) (nil) nil)" :binding)
    (bad "F flet duplicate names" "(flet ((f () 1) (f () 2)) (f))" :binding)
    (bad "F symbol-macrolet duplicate names" "(symbol-macrolet ((m 1) (m 2)) m)" :binding)
    (bad "F defun name not a symbol" "(defun 1 (x) x)" :shape)
    (bad "F duplicate parameter names" "(defun f (x x) x)" :lambda-list)
    (bad "F &rest with extra parameter" "(defun f (&rest a b) a)" :lambda-list)
    (bad "F wrong lambda-list keyword order" "(defun f (&key a &optional b) a)" :lambda-list)
    (bad "F &optional four-element spec" "(defun f (&optional (a 1 2 3)) a)" :lambda-list)
    (bad "F &allow-other-keys out of section" "(defun f (&allow-other-keys) 1)" :lambda-list)
    (bad "F &environment outside a macro" "(lambda (&environment e) 1)" :lambda-list)
    (bad "F eval-when illegal situation" "(eval-when (:bogus) 1)" :shape)
    (bad "F setf missing value" "(setf a)" :arity)
    (bad "F format unknown directive" "(format t \"~q\" x)" :shape)
    (bad "F format unterminated iteration" "(format t \"~{~a\" x)" :shape)
    (bad "F format orphan closing directive" "(format t \"~]\" x)" :shape)
    (bad "F multiple-value-bind non-symbol" "(multiple-value-bind (a 1) (values 1) a)" :shape)
    (bad "F dolist binding missing elements" "(dolist (x) (print x))" :binding)
    (bad "F handler-case too many parameters" "(handler-case (foo) (error (a b) a))" :binding)
    (bad "F flet missing lambda list" "(flet ((f)) (f))" :binding)
    (bad "F cond empty clause" "(cond ())" :binding)
    (bad "F number as operator" "(1 2 3)" :shape)
    (bad "F dotted pair in code position" "(a . b)" :shape)
    (bad "F nested contract error" "(defun f (x) (if 1 2 3 4))" :arity)
    (bad "F contract error inside unknown function's arguments" "(my-fn (if 1 2 3 4))" :arity)
    (bad "F nonexistent package" "(no-such-package-xyz:foo 1)" :read)
    (bad "F with-open-file missing stream name" "(with-open-file (s) (read s))" :binding)
    (bad "F defmethod missing lambda list" "(defmethod foo)" :arity)
    (bad "F check-type too many arguments" "(check-type x integer 5)" :shape)
    (bad "F defparameter too many arguments" "(defparameter *x* 1 2)" :shape)
    ;; Keep checking subsequent forms after a read failure (the host reader itself stops at the first error).
    (%ck "F resync and continue after read error"
         (equal (kinds "(no-such-package-xyz:foo 1) (if 1 2 3 4)") '(:read :arity)))
    ;; Sandbox: #. is not executed, only skipped and counted.
    (%ck "F #. skipped without error and counted"
         (multiple-value-bind (e s) (cl-paren-fix:scan-forms "(list #.(+ 1 2))")
           (and (null e) (= s 1))))
    (%ck "F checking continues after #."
         (multiple-value-bind (e s) (cl-paren-fix:scan-forms "(list #.(+ 1 2)) (if 1 2 3 4)")
           (and (= s 1) (equal (mapcar #'first e) '(:arity)))))
    (%ck "F scratch packages all cleaned up"
         (notany (lambda (p) (search "CL-PAREN-FIX-FORMS-" (package-name p)))
                 (list-all-packages)))
    (%ck "F *package* / *read-eval* unchanged"
         (let ((p *package*) (re *read-eval*))
           (cl-paren-fix:scan-forms "(defun f (x) (cl:+ x 1))")
           (and (eq p *package*) (eq re *read-eval*))))
    (%ck "F error shape is a three-element list"
         (let ((e (first (cl-paren-fix:scan-forms "(if 1 2 3 4)"))))
           (and (= (length e) 3) (eq (first e) :arity)
                (integerp (second e)) (stringp (third e)))))
    (%ck "F descend-unknown nil does not descend into arguments"
         (null (cl-paren-fix:scan-forms "(my-fn (if 1 2 3 4))" :descend-unknown nil))))
  ;; Architectural constraint: the third layer is fully opt-in; the default path is byte-for-byte unchanged from the first two layers.
  (let ((bad-text "(defun f (x) (if 1 2 3 4))"))
    (%ck "F scan still NIL on contract errors" (null (scan bad-text)))
    (%ck "F scan-syntax still NIL on contract errors" (null (scan-syntax bad-text)))
    (%ck "F balanced-p still T on contract errors" (balanced-p bad-text))
    (%ck "F fix-text leaves contract-error text untouched" (string= (fix-text bad-text) bad-text)))
  (let ((tmp (merge-pathnames "cl-paren-fix-forms-tmp.lisp" (uiop:temporary-directory))))
    (flet ((put (s) (with-open-file (o tmp :direction :output :if-exists :supersede
                                     :external-format :utf-8)
                      (write-string s o))))
      (put "(defun f (x) (if 1 2 3 4))
")
      (%ck "F cl-paren-fix:check-file skips third layer by default" (null (cl-paren-fix:check-file (namestring tmp))))
      (%ck "F cl-paren-fix:check-file :forms t reports contract errors"
           (equal (mapcar #'first (cl-paren-fix:check-file (namestring tmp) :forms t)) '(:arity)))
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "F cl-paren-fix:check-and-fix defaults to :ok" (and (eq status :ok) (null body))))
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp) :forms t)
        (%ck "F cl-paren-fix:check-and-fix :forms t → :fail + LISP-FORM-FAIL"
             (and (eq status :fail) (search "LISP-FORM-FAIL" body)
                  (search "not auto-repaired" body))))
      (%ck "F contract error: original unchanged"
           (string= (%read (namestring tmp)) "(defun f (x) (if 1 2 3 4))
"))
      ;; When the first two layers are not clean the third layer stays out
      ;; (reading unbalanced text always fails; appending would only be noise).
      (put "(defun f (x) (if 1 2 3 4)
")
      (%ck "F with paren errors :forms t still auto-repairs"
           (let ((r (cl-paren-fix:check-file (namestring tmp) :forms t)))
             (and (equal (mapcar #'car r) '(:unclosed))
                  (eq (nth-value 0 (cl-paren-fix:check-and-fix (namestring tmp) :forms t)) :fixed))))
      ;; Read-syntax errors take priority over the third layer.
      (put "(defun f (x) (if 1 2 3 4) '(a . b . c))
")
      (%ck "F with read-syntax errors third layer not appended"
           (equal (mapcar #'car (cl-paren-fix:check-file (namestring tmp) :forms t)) '(:dot)))
      (ignore-errors (delete-file tmp))))
  ;; The library's own source must have zero form-contract errors.
  (let ((files (append (directory (merge-pathnames "src/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "examples/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "test/*.lisp" (asdf:system-source-directory :cl-paren-fix))))))
    (dolist (f files)
      (%ck (format nil "F library source zero contract errors ~A" (file-namestring f))
           (null (cl-paren-fix:scan-forms (%read (namestring f))))))))

(defun run-tests ()
  "Run all tests; return the failure count (0 = all passed)."
  (setf *pass* 0 *fail* 0)
  (format t "~&=== cl-paren-fix regression tests ===~%")
  (%synthetic)
  (%midfile)
  (%syntax)
  (%delims)
  (%corpus)
  (%mid-mutation)
  (%check-hook)
  (%forms)
  (format t "~&~%=== Summary: ~D PASS / ~D FAIL ===~%" *pass* *fail*)
  (format t "~&~A~%" (if (zerop *fail*) "CL-PAREN-FIX-TEST-OK" "CL-PAREN-FIX-TEST-FAILED"))
  *fail*)