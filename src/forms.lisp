;;;; forms.lisp — layer 3 "form-syntax contract" checks (opt-in, off by default).
;;;; Responsibility boundaries of the three layers:
;;;;   1 scan        paren / string / comment closure   purely lexical, zero environment state, auto-repairable
;;;;   2 scan-syntax dot context / #n= #n# labels       purely lexical, zero environment state, report-only
;;;;   3 scan-forms  argument contracts of special forms and standard macros   checked after the host reader reads them, report-only
;;;; This layer is fully decoupled from the first two: no semantics of scan / scan-syntax / fix-text change;
;;;; check-file / check-and-fix do not call it by default (explicit :forms t or CLI --forms is required).
;;;; Unlike layer 2, this layer inevitably depends on environment state (whether packages exist, whether macros are loaded, *readtable*),
;;;; so it is an opt-in diagnostic only and never participates in auto-repair.
;;;;
;;;; Safety and determinism measures:
;;;;   *read-eval* bound to NIL -- never executes #. in the checked text; forms containing #. are skipped, not reported.
;;;;   Reading uses a one-shot scratch package -- symbols from the text are never interned into the user's current package.
;;;;   No macroexpand -- defun/when are themselves macros; checking after expansion would swallow errors;
;;;;   lambda expands into (function (lambda ...)), which re-expands forever. Contracts always check the original form.
;;;;   Unknown macros / unknown special forms are never descended into (syntax unknown; prefer false negatives over false positives).
;;;;   Depth cap 200, node budget 200000: pathological input cannot hang.
(in-package #:cl-paren-fix)

;;; ---- context and reporting ----

(defstruct %fctx
  (errors nil :type list)
  (index 0 :type fixnum)
  (budget 200000 :type fixnum)
  (descend t))

;;; The walkers are mutually recursive; forward declarations silence compile-time "undefined function" warnings.
(declaim (ftype (function (t %fctx fixnum &optional t) t) %walk))
(declaim (ftype (function (list %fctx fixnum) t) %walk-body))
(declaim (ftype (function (t %fctx fixnum) t) %walk-template))
(declaim (ftype (function (t %fctx fixnum t) t) %walk-list))
(declaim (ftype (function (t list %fctx fixnum t) t) %walk-op))
(declaim (ftype (function (t %fctx fixnum) t) %place-safe))

(defun %clip-form (form)
  (let ((*print-length* 4) (*print-level* 3) (*print-pretty* nil))
    (write-to-string form :escape t)))

(defun %clip-msg (s)
  (let ((one (with-output-to-string (o)
               (loop for c across s do
                 (write-char (if (char= c #\Newline) #\Space c) o)))))
    (if (> (length one) 160) (concatenate 'string (subseq one 0 160) "...") one)))

(defun %ferr (ctx kind fmt &rest args)
  (push (list kind (%fctx-index ctx) (apply #'format nil fmt args))
        (%fctx-errors ctx)))

(defun %proper-list-p (x &optional (limit 100000))
  "Proper-list test with a step cap (circular structures cannot hang)."
  (loop for tail = x then (cdr tail)
        for k from 0 below limit
        while (consp tail)
        finally (return (and (null tail) (< k limit)))))

(defun %arity (ctx op args min max)
  (let ((n (length args)))
    (cond ((< n min)
           (%ferr ctx :arity "~A requires at least ~D arguments, got ~D" op min n) nil)
          ((and max (> n max))
           (%ferr ctx :arity "~A takes at most ~D arguments, got ~D" op max n) nil)
          (t t))))

(defun %plain-sym (ctx x what)
  (or (symbolp x)
      (progn (%ferr ctx :shape "~A must be a symbol, got ~S" what (%clip-form x)) nil)))

(defun %fname (ctx x)
  (or (symbolp x)
      (and (consp x) (eq (first x) 'setf) (symbolp (second x)) (null (cddr x)))
      (progn (%ferr ctx :shape "function name must be a symbol or (setf symbol), got ~S"
                    (%clip-form x))
             nil)))

(defun %sym (ctx x what)
  "Bindable symbol: excludes keywords / T / NIL / lambda keywords / defined constants.
Tested on both implementations: LW signals an error directly; SBCL records it in the compilation unit but does not re-signal -- both count as errors."
  (or (and (symbolp x) (not (keywordp x)) (not (null x)) (not (eq x t))
           (not (member x lambda-list-keywords)) (not (constantp x)))
      (progn (%ferr ctx :shape "~A must be a bindable symbol, got ~S" what (%clip-form x))
             nil)))

;;; ---- lambda list validation ----

(defun %ll (ctx ll mode &optional (depth 0))
  "Validate a lambda list. mode is :ordinary (defun/lambda/flet),
:macro (defmacro/macrolet/destructuring-bind/deftype; allows &whole &environment
&body, nested destructuring and dotted-list tails), or :generic (defgeneric/defmethod;
required parameters may be (var specializer)). Returns T/NIL; errors are reported as :lambda-list. Lenient rather than strict: anything uncertain passes."
  (when (>= depth 50)
    (%ferr ctx :lambda-list "lambda list nested too deeply (>50 levels)")
    (return-from %ll nil))
  (let ((state 0) (rest-left 0) (names nil) (ok t) (steps 0) (tail ll))
    ;; state: 0 required 1 &optional 2 &rest/&body 3 &key 4 &aux
    (labels ((bad (fmt &rest args)
               (setf ok nil) (apply #'%ferr ctx :lambda-list fmt args))
             (collect (x) (when (and (symbolp x) (/= state 4)) (push x names)))
             (var (x)
               (cond ((symbolp x) (collect x) (%sym ctx x "lambda parameter"))
                     ((and (eq mode :macro) (consp x)) (%ll ctx x :macro (1+ depth)))
                     (t (bad "invalid lambda parameter ~S" (%clip-form x)) nil)))
             (entry (x lo hi)
               (cond
                 ((symbolp x) (collect x) (%sym ctx x "lambda parameter"))
                 ((and (%proper-list-p x) (<= lo (length x) hi))
                  (let ((head (first x)))
                    (cond ((symbolp head) (collect head) (%sym ctx head "lambda parameter"))
                          ;; &key ((:keyword variable) init supplied-p): must be tested before nested destructuring
                          ((and (= state 3) (%proper-list-p head) (= (length head) 2)
                                (keywordp (first head)))
                           (collect (second head)) (%sym ctx (second head) "lambda parameter"))
                          ((and (eq mode :macro) (consp head))
                           (%ll ctx head :macro (1+ depth)))
                          (t (bad "invalid lambda parameter ~S" (%clip-form x)) nil)))
                  (when (and (= (length x) 3) (third x))
                    (collect (third x)) (%sym ctx (third x) "supplied-p parameter"))
                  t)
                 (t (bad "invalid lambda parameter ~S" (%clip-form x)) nil))))
      (loop while (and (consp tail) (< steps 10000)) do
        (incf steps)
        (let ((x (car tail)))
          (cond
            ((and (symbolp x) (member x lambda-list-keywords))
             (case x
               (&allow-other-keys
                (unless (= state 3) (bad "&allow-other-keys may only appear inside the &key section")))
               ((&whole &environment)
                (cond ((not (eq mode :macro))
                       (bad "~A is only legal in macro lambda lists" x))
                      ((null (cdr tail)) (bad "~A is missing its parameter" x))
                      (t (var (second tail)) (setf tail (cdr tail)))))
               (t
                (let ((ns (case x
                            (&optional 1) (&rest 2) (&body 2) (&key 3) (&aux 4)
                            (t nil))))
                  (cond ((null ns) (bad "unknown lambda keyword ~A" x))
                        ((< ns state) (bad "lambda keyword ~A out of order (appears after a later section)" x))
                        ((= ns state) (bad "duplicate lambda keyword ~A" x))
                        (t (setf state ns
                                 rest-left (if (= ns 2) 1 0))))))))
            ((= state 2)
             (cond ((plusp rest-left) (var x) (decf rest-left))
                   (t (bad "only one parameter may follow &rest/&body, extra ~S" (%clip-form x)))))
            ((= state 0)
             (cond ((and (eq mode :generic) (%proper-list-p x) (= (length x) 2))
                    (collect (first x)) (%sym ctx (first x) "lambda parameter"))
                   (t (var x))))
            ((= state 1) (entry x 1 3))
            ((= state 3) (entry x 1 3))
            (t (entry x 1 2))))
        (setf tail (cdr tail)))
      (cond ((>= steps 10000) (bad "lambda list too long or circular"))
            ;; macro lambda lists allow a dotted-list tail ((a . b) destructuring); other modes require a proper list
            (tail (if (eq mode :macro)
                      (var tail)
                      (bad "lambda list must be a proper list, got ~S" (%clip-form ll)))))
      (let ((seen (make-hash-table :test 'eq)))
        (dolist (n names)
          (if (gethash n seen)
              (bad "duplicate lambda parameter name: ~A" n)
              (setf (gethash n seen) t))))
      ok)))

;;; ---- binding list validation ----

(defun %dup-check (ctx names what)
  "Duplicate names in parallel bindings are a defect (observed: LW warns for do, SBCL for flet/labels/macrolet).
Duplicates in sequential bindings (let*/do*/prog*) are legal successive shadowing and are not checked here."
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (n names)
      (when (symbolp n)
        (if (gethash n seen)
            (%ferr ctx :binding "duplicate ~A: ~A" what n)
            (setf (gethash n seen) t))))))

(defun %let-bindings (ctx bindings &optional (parallel t))
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "let binding list must be a proper list, got ~S" (%clip-form bindings))
    (return-from %let-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((symbolp b) (push b names) (%sym ctx b "let binding name"))
            ((and (%proper-list-p b) (<= 1 (length b) 2))
             (push (first b) names) (%sym ctx (first b) "let binding name"))
            (t (%ferr ctx :binding "invalid let binding ~S (expected a symbol or (symbol [init]))"
                      (%clip-form b)))))
    (when parallel (%dup-check ctx names "let binding name"))))

(defun %fn-bindings (ctx bindings mode depth)
  "Local definitions for flet / labels / macrolet: (name lambda-list . body)."
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "local definition list must be a proper list, got ~S" (%clip-form bindings))
    (return-from %fn-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((not (%proper-list-p b))
             (%ferr ctx :binding "local definition must be a proper list (name lambda-list . body): ~S"
                    (%clip-form b)))
            ((< (length b) 2)
             (%ferr ctx :binding "local definition is missing its lambda list: ~S" (%clip-form b)))
            (t (push (first b) names)
               (if (eq mode :macro)
                   (%plain-sym ctx (first b) "macro name")
                   (%fname ctx (first b)))
               (%ll ctx (second b) mode)
               (%walk-body (cddr b) ctx depth))))
    (%dup-check ctx names "local definition name")))

(defun %var-list (ctx vars what)
  (unless (%proper-list-p vars)
    (%ferr ctx :binding "~A must be a proper list, got ~S" what (%clip-form vars))
    (return-from %var-list nil))
  (dolist (v vars) (%sym ctx v what)))

(defun %do-bindings (ctx bindings depth &optional (parallel t))
  "do/do* bindings: a symbol or (var [init [step]])."
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "do binding list must be a proper list, got ~S" (%clip-form bindings))
    (return-from %do-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((symbolp b) (push b names) (%sym ctx b "do binding name"))
            ((and (%proper-list-p b) (<= 1 (length b) 3))
             (push (first b) names)
             (%sym ctx (first b) "do binding name")
             (%walk (second b) ctx (1+ depth))
             (%walk (third b) ctx (1+ depth)))
            (t (%ferr ctx :binding "invalid do binding ~S (expected a symbol or (var [init [step]]))"
                      (%clip-form b)))))
    (when parallel (%dup-check ctx names "do binding name"))))

(defun %prog-bindings (ctx bindings depth &optional (parallel t))
  "prog/prog* bindings: a symbol or (var [init])."
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "prog binding list must be a proper list, got ~S" (%clip-form bindings))
    (return-from %prog-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((symbolp b) (push b names) (%sym ctx b "prog binding name"))
            ((and (%proper-list-p b) (<= 1 (length b) 2))
             (push (first b) names)
             (%sym ctx (first b) "prog binding name")
             (%walk (second b) ctx (1+ depth)))
            (t (%ferr ctx :binding "invalid prog binding ~S" (%clip-form b)))))
    (when parallel (%dup-check ctx names "prog binding name"))))

(defun %clause-list (ctx clauses what min-len)
  (unless (%proper-list-p clauses)
    (%ferr ctx :binding "~A must be a proper list, got ~S" what (%clip-form clauses))
    (return-from %clause-list nil))
  (dolist (c clauses)
    (unless (and (%proper-list-p c) (>= (length c) min-len))
      (%ferr ctx :binding "each clause of ~A must be a proper list with at least ~D elements: ~S"
             what min-len (%clip-form c)))))

(defun %with-binding (ctx binding what min-len &optional (parity nil))
  "Binding list of with-* macros: the first element is the variable name; minimum length min-len;
parity applies to (length - min-len) and requires keyword/value pairs."
  (cond ((not (%proper-list-p binding))
         (%ferr ctx :binding "~A binding must be a proper list, got ~S" what (%clip-form binding))
         nil)
        ((< (length binding) min-len)
         (%ferr ctx :binding "~A binding requires at least ~D elements, got ~D" what min-len
                (length binding))
         nil)
        ((and parity (not (funcall parity (- (length binding) min-len))))
         (%ferr ctx :binding "keyword/value entries in ~A binding must come in pairs: ~S" what (%clip-form binding))
         nil)
        (t (%plain-sym ctx (first binding) (format nil "variable name of ~A binding" what)))))

;;; ---- format control strings ----

(defparameter +format-directives+ "ASDBOXREFG$CW%&|_IT<>*?[]{}();^~P")

(defun %format-control (ctx control)
  "Checks only two high-confidence items: the directive-character whitelist, plus pairing balance of the four directive families iteration/conditional/case/alignment.
Prefix parameters (digits / v / V / # / 'char) and modifiers (: @) are skipped per the syntax; a double tilde is a literal tilde;
a tilde followed by a newline is a continuation line. Not applicable when the control string is not a literal (the caller is responsible)."
  (let ((n (length control)) (i 0) (stack nil) (ok t))
    (labels ((bad (fmt &rest args) (setf ok nil) (apply #'%ferr ctx :shape fmt args)))
      (loop while (< i n) do
        (if (char/= (schar control i) #\~)
            (incf i)
            (let ((j (1+ i)))
              (cond
                ((>= j n) (bad "format control string ends with a lone tilde") (setf i n))
                (t
                 (loop while (< j n) do
                   (let ((d (schar control j)))
                     (cond ((or (digit-char-p d) (char= d #\,)
                                (char= d #\v) (char= d #\V) (char= d #\#))
                            (incf j))
                           ((char= d #\') (incf j 2))
                           (t (return)))))
                 (loop while (and (< j n) (member (schar control j) '(#\: #\@)))
                       do (incf j))
                 (cond
                   ((>= j n) (bad "format directive incomplete after the tilde") (setf i n))
                   (t
                    (let ((d (char-upcase (schar control j))))
                      (cond
                        ((char= d #\Newline)
                         (incf j)
                         (loop while (and (< j n)
                                          (member (schar control j)
                                                  '(#\Space #\Tab #\Newline)))
                               do (incf j))
                         (setf i j))
                        ((not (find d +format-directives+))
                         (bad "format unknown directive character ~S" (schar control j))
                         (setf i (1+ j)))
                        (t
                         (case d
                           ((#\[ #\{ #\( #\<) (push d stack))
                           ((#\] #\} #\) #\>)
                            (let ((want (case d (#\] #\[) (#\} #\{) (#\) #\() (#\> #\<))))
                              (cond ((null stack)
                                     (bad "format extraneous closing directive ~S" d))
                                    ((char/= (car stack) want)
                                     (bad "format closing directive ~S does not match opening directive ~S"
                                          d (car stack)))
                                    (t (pop stack))))))
                         (setf i (1+ j))))))))))))
      (when stack (bad "format control string has unclosed iteration/conditional/case/alignment directives"))
      ok)))

;;; ---- form walking ----

(defun %place-safe (form ctx depth)
  "Entry point for place contexts: symbol places pass directly; everything else is walked as a place."
  (if (symbolp form) nil (%walk form ctx (1+ depth) t)))

(defun %walk-body (forms ctx depth)
  (dolist (f forms)
    ;; A declare at the head of a body is a declaration, not a call; docstrings are string atoms and are skipped naturally.
    (unless (and (consp f) (eq (first f) 'declare))
      (%walk f ctx (1+ depth)))))

(defun %walk (form ctx depth &optional place-p)
  (when (or (>= depth 200) (<= (%fctx-budget ctx) 0))
    (return-from %walk nil))
  (decf (%fctx-budget ctx))
  (cond ((atom form) nil)
        ((not (%proper-list-p form))
         (%ferr ctx :shape "dotted pair in code position cannot be a form: ~S" (%clip-form form)) nil)
        (t (%walk-list form ctx depth place-p))))

(defun %walk-template (tpl ctx depth)
  "Backquote template: arguments of unquote / unquote-splicing are forms; everything else is descended into as template structure."
  (when (or (>= depth 200) (<= (%fctx-budget ctx) 0))
    (return-from %walk-template nil))
  (decf (%fctx-budget ctx))
  (cond ((atom tpl) nil)
        ((not (%proper-list-p tpl)) nil)
        (t (let ((op (first tpl)))
             (cond ((and (symbolp op)
                         (or (string-equal (symbol-name op) "UNQUOTE")
                             (string-equal (symbol-name op) "UNQUOTE-SPLICING")))
                    (when (%arity ctx op (rest tpl) 1 1)
                      (%walk (second tpl) ctx (1+ depth))))
                   ((and (symbolp op) (macro-function op)
                         (string-equal (symbol-name op) "QUASIQUOTE"))
                    (when (%arity ctx op (rest tpl) 1 1)
                      (%walk-template (second tpl) ctx (1+ depth))))
                   (t (dolist (e tpl) (%walk-template e ctx (1+ depth)))))))))

(defun %walk-list (form ctx depth place-p)
  (let ((op (first form)) (args (rest form)))
    (cond
      ((eq op 'quote) nil)
      ;; (setf accessor) in a place context takes a single argument and is not a call
      ((and place-p (eq op 'setf) (null (rest args)))
       (%walk (first args) ctx (1+ depth) t))
      ((eq op 'function)
       (when (%arity ctx op args 1 1)
         (let ((f (first args)))
           (when (and (consp f) (%proper-list-p f) (eq (first f) 'lambda))
             (%walk f ctx (1+ depth))))))
      ((consp op)
       (when (and (%proper-list-p op) (eq (first op) 'lambda))
         (%walk op ctx (1+ depth)))
       (%walk-body args ctx depth))
      ((not (symbolp op))
       (%ferr ctx :shape "operator position is neither a symbol nor a lambda form: ~S" (%clip-form op)))
      ;; Backquote templates: SBCL reads them as (sb-int:quasiquote template); LW has already expanded them into a bq call at read time.
      ;; Identify the real quasiquote macro by symbol name so template descent is consistent across implementations.
      ((and (macro-function op) (string-equal (symbol-name op) "QUASIQUOTE"))
       (when (%arity ctx op args 1 1) (%walk-template (first args) ctx (1+ depth))))
      (t (%walk-op op args ctx depth place-p)))))

(defun %walk-args-tolerant (args ctx depth)
  "Arguments of an unknown operator (ordinary function call / macro not yet loaded) may be data rather than code,
e.g. the character list in (define-delimiter-table v (#\\Space #\\Tab ...)).
Descend only into elements that look like forms: proper lists whose car is a symbol or a lambda form; let the rest pass.
This neither misses real contract errors inside arguments (e.g. (my-fn (if 1 2 3 4))) nor misreads data as calls."
  (dolist (a args)
    (when (and (consp a) (%proper-list-p a))
      (let ((op (first a)))
        (when (or (symbolp op)
                  (and (consp op) (%proper-list-p op) (eq (first op) 'lambda)))
          (%walk a ctx (1+ depth)))))))

(defun %walk-op (op args ctx depth place-p)
  (declare (ignore place-p))
  (flet ((chk (min max) (%arity ctx op args min max))
         (body (from) (%walk-body (nthcdr from args) ctx depth))
         (all () (%walk-body args ctx depth))
         (at (k) (%walk (nth k args) ctx (1+ depth)))
         (place (k) (%walk (nth k args) ctx (1+ depth) t)))
    (case op
      ;; ---- special forms (the 25 in the CL standard; quote/function are handled in %walk-list)----
      (block (when (chk 1 nil) (%plain-sym ctx (first args) "block name") (body 1)))
      (catch (when (chk 1 nil) (all)))
      (eval-when
        (when (chk 1 nil)
          (let ((sit (first args)))
            (cond ((not (%proper-list-p sit))
                   (%ferr ctx :binding "eval-when situation list must be a proper list: ~S"
                          (%clip-form sit)))
                  (t (dolist (s sit)
                       (unless (member s '(:compile-toplevel :load-toplevel :execute
                                           compile load eval))
                         (%ferr ctx :shape "eval-when invalid situation ~S" s))))))
          (body 1)))
      ((flet labels)
       (when (chk 1 nil) (%fn-bindings ctx (first args) :ordinary depth) (body 1)))
      (go (when (chk 1 1)
            (unless (or (symbolp (first args)) (integerp (first args)))
              (%ferr ctx :shape "go tag must be a symbol or an integer: ~S" (%clip-form (first args))))))
      (if (when (chk 2 3) (all)))
      ((let let*)
       (when (chk 1 nil)
         (%let-bindings ctx (first args) (eq op 'let))
         (when (%proper-list-p (first args))
           (dolist (b (first args))
             (when (consp b) (%walk (second b) ctx (1+ depth)))))
         (body 1)))
      (load-time-value (when (chk 1 2) (at 0)))
      (locally (all))
      (macrolet
       (when (chk 1 nil) (%fn-bindings ctx (first args) :macro depth) (body 1)))
      (multiple-value-call (when (chk 1 nil) (all)))
      (multiple-value-prog1 (when (chk 1 nil) (all)))
      (progn (all))
      (progv (when (chk 2 nil) (all)))
      (return-from
        (when (chk 1 2) (%plain-sym ctx (first args) "return-from block name") (at 1)))
      (setq
        (let ((n (length args)))
          (cond ((oddp n) (%ferr ctx :arity "SETQ requires an even number of arguments, got ~D" n))
                (t (loop for tail on args by #'cddr do
                     (unless (symbolp (first tail))
                       (%ferr ctx :shape "SETQ target must be a symbol, got ~S"
                              (%clip-form (first tail))))
                     (%walk (second tail) ctx (1+ depth)))))))
      (symbol-macrolet
        (when (chk 1 nil)
          (let ((bs (first args)))
            (cond ((not (%proper-list-p bs))
                   (%ferr ctx :binding "symbol-macrolet bindings must be a proper list: ~S"
                          (%clip-form bs)))
                  (t (let ((names nil))
                       (dolist (b bs)
                         (cond ((and (%proper-list-p b) (= (length b) 2))
                                (push (first b) names)
                                (%plain-sym ctx (first b) "symbol-macrolet name")
                                (%walk (second b) ctx (1+ depth)))
                               (t (%ferr ctx :binding
                                         "symbol-macrolet binding must be (symbol expansion): ~S"
                                         (%clip-form b)))))
                       (%dup-check ctx names "symbol-macrolet name")))))
          (body 1)))
      (tagbody (all))
      (the (when (chk 2 2) (at 1)))
      (throw (when (chk 2 2) (all)))
      (unwind-protect (when (chk 1 nil) (all)))
      ;; ---- definitions ----
      (defun
        (when (chk 2 nil)
          (%fname ctx (first args))
          (%ll ctx (second args) :ordinary)
          (body 2)))
      (defmacro
        (when (chk 2 nil)
          (%plain-sym ctx (first args) "macro name")
          (%ll ctx (second args) :macro)
          (body 2)))
      (lambda (when (chk 1 nil) (%ll ctx (first args) :ordinary) (body 1)))
      (deftype
        (when (chk 2 nil)
          (%plain-sym ctx (first args) "type name")
          (%ll ctx (second args) :macro)
          (body 2)))
      (defgeneric
        (when (chk 2 nil) (%fname ctx (first args)) (%ll ctx (second args) :generic)))
      (defmethod
        (when (chk 2 nil)
          (%fname ctx (first args))
          ;; the name may be followed by qualifiers (:before/:after/:around); the first list after them is the lambda list
          (let ((tail (cdr args)) (ll nil) (rest nil))
            (loop while tail do
              (let ((e (car tail)))
                (cond ((and (null ll) (consp e)) (setf ll e rest (cdr tail)))
                      (t (pop tail)))))
            (cond ((null ll) (%ferr ctx :shape "defmethod is missing its lambda list"))
                  (t (%ll ctx ll :generic) (%walk-body rest ctx depth))))))
      (define-modify-macro
        (when (chk 3 nil)
          (%plain-sym ctx (first args) "macro name")
          (%ll ctx (second args) :macro)))
      ((defparameter defvar defconstant)
        (when (chk 1 3)
          (%plain-sym ctx (first args) "variable name")
          (when (and (= (length args) 3) (not (stringp (third args))))
            (%ferr ctx :shape "third argument of ~A (the documentation string) must be a string: ~S"
                   op (%clip-form (third args))))
          (at 1)))
      (define-symbol-macro
        (when (chk 2 2) (%plain-sym ctx (first args) "symbol macro name") (at 1)))
      (define-condition
        (when (chk 2 nil)
          (%plain-sym ctx (first args) "condition name")
          (%clause-list ctx (second args) "define-condition parent type list" 0)
          (when (%proper-list-p (third args))
            (%clause-list ctx (third args) "define-condition slot list" 0))))
      (defclass
        (when (chk 3 nil)
          (%plain-sym ctx (first args) "class name")
          (%clause-list ctx (second args) "defclass superclass list" 0)
          (%clause-list ctx (third args) "defclass slot list" 0)))
      (defstruct
        (when (chk 1 nil)
          (let ((nm (first args)))
            (unless (or (symbolp nm) (and (consp nm) (symbolp (first nm))))
              (%ferr ctx :shape "defstruct name must be a symbol or (symbol . options): ~S"
                     (%clip-form nm))))))
      (defpackage
        (when (chk 1 nil)
          (unless (or (symbolp (first args)) (stringp (first args)))
            (%ferr ctx :shape "defpackage name must be a symbol or a string: ~S"
                   (%clip-form (first args))))))
      (in-package
        (when (chk 1 1)
          (unless (or (symbolp (first args)) (stringp (first args)))
            (%ferr ctx :shape "in-package name must be a symbol or a string: ~S"
                   (%clip-form (first args))))))
      ;; ---- conditionals / iteration ----
      ((when unless) (when (chk 1 nil) (all)))
      (cond
        (%clause-list ctx args "cond clause" 1)
        (dolist (c args)
          (when (%proper-list-p c) (%walk-body c ctx depth))))
      ((case ecase typecase etypecase)
        (when (chk 1 nil)
          (%clause-list ctx (rest args) "case clause" 1)
          (at 0)
          (dolist (c (rest args))
            (when (%proper-list-p c) (%walk-body (rest c) ctx depth)))))
      ((ccase ctypecase)
        (when (chk 1 nil)
          (%clause-list ctx (rest args) "case clause" 1)
          (place 0)
          (dolist (c (rest args))
            (when (%proper-list-p c) (%walk-body (rest c) ctx depth)))))
      ((dolist dotimes)
        (when (chk 1 nil)
          (let ((b (first args)))
            (cond ((not (%proper-list-p b))
                   (%ferr ctx :binding "~A binding must be a proper list: ~S" op (%clip-form b)))
                  ((not (<= 2 (length b) 3))
                   (%ferr ctx :binding "~A binding must be (var sequence/count [result]): ~S"
                          op (%clip-form b)))
                  (t (%plain-sym ctx (first b) (format nil "~A variable" op))
                     (%walk (second b) ctx (1+ depth))
                     (%walk (third b) ctx (1+ depth)))))
          (body 1)))
      ((do do*)
        (when (chk 2 nil)
          (%do-bindings ctx (first args) depth (eq op 'do))
          (let ((end (second args)))
            (cond ((not (%proper-list-p end))
                   (%ferr ctx :binding "do end-test must be a proper list: ~S" (%clip-form end)))
                  ((null end) (%ferr ctx :binding "do end-test cannot be empty"))
                  (t (%walk-body end ctx depth))))
          (body 2)))
      (loop nil) ; loop has its own syntax; this layer does not descend into it (prefer false negatives over false positives)
      ;; ---- multiple values ----
      (multiple-value-bind
        (when (chk 2 nil)
          (%var-list ctx (first args) "multiple-value-bind variable list")
          (at 1) (body 2)))
      (multiple-value-setq
        (when (chk 2 2)
          (%var-list ctx (first args) "multiple-value-setq variable list")
          (at 1)))
      (multiple-value-list (when (chk 1 1) (all)))
      (prog1 (when (chk 1 nil) (all)))
      (prog2 (when (chk 2 nil) (all)))
      ((prog prog*)
        (when (chk 1 nil) (%prog-bindings ctx (first args) depth (eq op 'prog)) (body 1)))
      (return (when (chk 0 1) (all)))
      (destructuring-bind
        (when (chk 2 nil)
          (%ll ctx (first args) :macro)
          (at 1) (body 2)))
      ;; ---- assignment / modify macros ----
      ((setf psetf)
        (let ((n (length args)))
          (cond ((or (zerop n) (oddp n))
                 (%ferr ctx :arity "~A requires an even number (>=2) of arguments, got ~D" op n))
                (t (loop for tail on args by #'cddr do
                     (%place-safe (first tail) ctx depth)
                     (%walk (second tail) ctx (1+ depth)))))))
      (push (when (chk 2 2) (at 0) (place 1)))
      (pop (when (chk 1 1) (place 0)))
      (pushnew (when (chk 2 nil) (at 0) (place 1) (%walk-body (nthcdr 2 args) ctx depth)))
      ((incf decf) (when (chk 1 2) (place 0) (at 1)))
      (shiftf
        (when (chk 2 nil)
          (loop for k from 0 below (1- (length args)) do
            (%place-safe (nth k args) ctx depth))
          (at (1- (length args)))))
      (rotatef
        (loop for k from 0 below (length args) do (%place-safe (nth k args) ctx depth)))
      (assert
        (when (chk 1 nil)
          (at 0)
          (when (and (second args) (not (%proper-list-p (second args))))
            (%ferr ctx :binding "assert place list must be a proper list: ~S"
                   (%clip-form (second args))))
          (when (%proper-list-p (second args))
            (dolist (p (second args)) (%place-safe p ctx depth)))
          (%walk-body (nthcdr 2 args) ctx depth)))
      (check-type
        (when (chk 2 3)
          (place 0)
          (when (and (= (length args) 3) (not (stringp (third args))))
            (%ferr ctx :shape "third argument of check-type (the description string) must be a string: ~S"
                   (%clip-form (third args))))))
      ;; ---- with-* family ----
      (with-open-file
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "with-open-file" 2 #'evenp)
            (%walk-body (first args) ctx depth))
          (body 1)))
      (with-open-stream
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "with-open-stream" 2)
            (%walk-body (first args) ctx depth))
          (body 1)))
      (with-input-from-string
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "with-input-from-string" 2 #'evenp)
            (%walk-body (first args) ctx depth))
          (body 1)))
      (with-output-to-string
        (when (chk 1 nil)
          ;; (var) or (var string {keyword value}*): length 1, or length >=2 with (length-2) even
          (when (%with-binding ctx (first args) "with-output-to-string" 1
                               (lambda (k) (or (zerop k) (oddp k))))
            (%walk-body (first args) ctx depth))
          (body 1)))
      (with-hash-table-iterator
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "with-hash-table-iterator" 2)
            (%walk-body (first args) ctx depth))
          (body 1)))
      (with-package-iterator
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "with-package-iterator" 2)
            (%walk-body (rest (first args)) ctx depth))
          (body 1)))
      (print-unreadable-object
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "print-unreadable-object" 2 #'evenp)
            (%walk-body (first args) ctx depth))
          (body 1)))
      (with-simple-restart
        (when (chk 1 nil)
          (when (%with-binding ctx (first args) "with-simple-restart" 2)
            (%walk-body (rest (first args)) ctx depth))
          (body 1)))
      ((with-slots with-accessors)
        (when (chk 2 nil)
          (%clause-list ctx (first args) (format nil "~A slot list" op) 0)
          (at 1) (body 2)))
      (with-standard-io-syntax (all))
      (with-condition-restarts (when (chk 2 nil) (all)))
      ;; ---- condition system ----
      (handler-case
        (when (chk 1 nil)
          (at 0)
          (%clause-list ctx (rest args) "handler-case clause" 1)
          (dolist (c (rest args))
            (when (%proper-list-p c)
              (let ((ll (second c)))
                (unless (or (null ll) (and (%proper-list-p ll) (<= (length ll) 1)))
                  (%ferr ctx :binding "handler-case clause variable list allows at most one variable: ~S"
                         (%clip-form ll))))
              (%walk-body (cddr c) ctx depth)))))
      (handler-bind
        (when (chk 1 nil)
          (at 0)
          (%clause-list ctx (rest args) "handler-bind clause" 2)
          (dolist (c (rest args))
            (when (%proper-list-p c) (%walk (second c) ctx (1+ depth))))))
      (restart-case
        (when (chk 1 nil)
          (at 0)
          (%clause-list ctx (rest args) "restart-case clause" 1)
          (dolist (c (rest args))
            (when (%proper-list-p c)
              (%plain-sym ctx (first c) "restart name")
              (unless (%proper-list-p (second c))
                (%ferr ctx :binding "restart-case clause variable list must be a proper list: ~S"
                       (%clip-form (second c))))
              ;; after the variable list come :interactive/:report/:test keyword+value pairs and the body;
              ;; keywords are atoms and are skipped naturally; values (lambda/string) are walked as forms.
              (%walk-body (cddr c) ctx depth)))))
      (ignore-errors (all))
      ;; ---- format ----
      (format
        (when (chk 2 nil)
          (at 0)
          (when (stringp (second args)) (%format-control ctx (second args)))
          (%walk-body (nthcdr 2 args) ctx depth)))
      ;; ---- declaration markers / unknown ----
      ((declare proclaim declaim) nil)
      (otherwise
       (cond ((or (macro-function op) (special-operator-p op)) nil)
             ((%fctx-descend ctx) (%walk-args-tolerant args ctx depth))
             (t nil))))))

;;; ---- reading top-level forms (sandbox + resync on failure)----

(defparameter *forms-scratch-seq* 0)

(defun %skip-trivia (text i n)
  "Skip whitespace / line comments / nested block comments; return the offset of the next substantive character."
  (let ((i i))
    (loop while (< i n) do
      (let ((c (schar text i)))
        (cond ((member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed))
               (incf i))
              ((char= c #\;)
               (let ((j (position #\Newline text :start i)))
                 (setf i (if j (1+ j) n))))
              ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
               (incf i 2)
               (let ((depth 1))
                 (loop while (and (< i n) (plusp depth)) do
                   (cond ((and (char= (schar text i) #\#) (< (1+ i) n)
                               (char= (schar text (1+ i)) #\|))
                          (incf depth) (incf i 2))
                         ((and (char= (schar text i) #\|) (< (1+ i) n)
                               (char= (schar text (1+ i)) #\#))
                          (decf depth) (incf i 2))
                         (t (incf i))))))
              (t (return)))))
    i))

(defun %matching-close (events open-idx)
  "Find in the paren event table the closing-paren offset matching the opener at open-idx; return NIL if not found."
  (let ((depth 0) (started nil))
    (dolist (e events)
      (let ((idx (second e)))
        (cond ((and (not started) (= idx open-idx) (eq (first e) :open))
               (setf started t depth 1))
              (started
               (if (eq (first e) :open)
                   (incf depth)
                   (progn (decf depth)
                          (when (zerop depth) (return-from %matching-close idx))))))))
    nil))

(defun %read-top-forms (text ctx)
  "Read top-level forms one by one with the host reader and check their contracts. Returns the number of skipped forms.
On a read failure, use layer 1's paren events to resync precisely past the current form and keep checking subsequent forms,
so this layer still produces a complete error list (the host reader itself stops at the first error).
Forms containing #. are rejected because *read-eval* is NIL: skipped rather than reported (the checked text is never executed)."
  (let* ((seq (incf *forms-scratch-seq*))
         (pkg (make-package (format nil "CL-PAREN-FIX-FORMS-~D" seq)
                            :use '("COMMON-LISP")))
         (n (length text))
         (eof (gensym "EOF"))
         (events nil)
         (skipped 0))
    (unwind-protect
        (let ((*package* pkg) (*read-eval* nil))
          (with-input-from-string (s text)
            (loop
              (let ((st (file-position s)))
                (when (>= st n) (return))
                (setf (%fctx-index ctx) (%skip-trivia text st n))
                (let* ((err nil)
                       (form (handler-case (read s nil eof)
                               (error (e) (setf err e) nil))))
                  (cond
                    (err
                     (unless events (setf events (%tokenize text)))
                     (let* ((j (%skip-trivia text st n))
                            (resume
                              (cond ((and (< j n) (char= (schar text j) #\())
                                     (let ((cl (%matching-close events j)))
                                       (if cl (1+ cl) nil)))
                                    ((< j n) (%token-end text j n))
                                    (t nil)))
                            (msg (princ-to-string err))
                            (span (and resume (subseq text st (min resume n)))))
                       (cond
                         ((or (null resume) (<= resume st)) (return))
                         ((or (search "READ-EVAL" (string-upcase msg))
                              (and span (search "#." span)))
                          (incf skipped))
                         (t (%ferr ctx :read "host reader failed to read: ~A"
                                   (%clip-msg msg))))
                       (file-position s resume)))
                    ((eq form eof) (return))
                    (t (%walk form ctx 0)))))))
          skipped)
      (ignore-errors (delete-package pkg)))))

;;; ---- public interface ----

(defun scan-forms (text &key (descend-unknown t))
  "Layer 3 (opt-in): form-syntax contract checks. Returns (values errors skipped).
errors = ((kind index detail) ...); index is the 0-based start offset of the offending
top-level form, detail is a human-readable description; kind is one of :read :arity :lambda-list :binding :shape.
skipped = number of top-level forms skipped because #. read-time evaluation was rejected by the sandbox. errors=NIL when there are no errors.

Checks: argument counts of special forms and standard macros; lambda list validity
(shape / keyword order / duplicate names / non-bindable symbols); binding shapes of let/flet/do/prog etc.; clause shapes of case/cond/handler-case;
name shapes of defun/defclass/defpackage etc.; setq/setf targets and pairing;
format control string directive whitelist and pairing balance.

Relationship to the first two layers: fully independent; changes none of the semantics of scan / scan-syntax / fix-text.
This layer reads forms with the host reader, so it depends on environment state (whether packages exist, whether macros are loaded, *readtable*) --
the essential difference from the zero-environment-state layer 2, and the reason it must be opt-in.
Safety measures: *read-eval* bound to NIL (never executes #. in the checked text);
reading uses a one-shot scratch package (no pollution of the user's current package); no macroexpand (avoids swallowing errors and infinite re-expansion of lambda);
loaded macros and unknown special forms are not descended into; arguments of ordinary function calls are descended into only for call-like elements
(lists whose car is a symbol or a lambda form); data arguments such as character lists always pass;
depth cap 200, node budget 200000.
Known boundaries: loop is not descended into; #+/#- checks only the selected branch;
option lists of defclass/defstruct/defpackage are not descended into; backquote templates are descended into on SBCL but already expanded at read time on LW.
Callers should first confirm with scan / scan-syntax that the first two layers are clean -- unbalanced text will inevitably fail to read."
  (let ((ctx (make-%fctx :descend descend-unknown)))
    (let ((skipped (%read-top-forms text ctx)))
      (values (nreverse (%fctx-errors ctx)) skipped))))