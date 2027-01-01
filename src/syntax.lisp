;;;; syntax.lisp — deterministic read-syntax checking layer (dot context / #n= #n# labels).
;;;; Same lexical state machine as scan.lisp, plus token-level validation.
;;;; Zero dependencies, zero environment state: never touches *readtable* / *package* / *features* / *read-eval*,
;;;; so it is immune to reader-macro pollution in hot images and produces no false positives from "package not loaded".
;;;; Responsibility boundary: reports read-syntax errors only, not paren balance (that is %scan), no repairs, no form-syntax checks
;;;; (argument validity of defun/if/let/loop/format is the compiler's job; the reader itself cannot check it either).
(in-package #:cl-paren-fix)

;;; declaim scope is the compilation unit; compile-file does not inherit across files, so this file redeclares the table type and inline.
(declaim (type (simple-array fixnum 1) *delim-table*)
         (inline %delimiter-p))

(defun %token-end (text i n)
  "Scan from i to the end of the token; return the end offset (exclusive). Handles \\ single escapes and |...| multiple-escape sections.
Delimiter check = table lookup (whitespace / prefix macros ' ` , / parens / quote / semicolon / # / | / \\);
| and \\ are handled in the cond before that check. #\. is a constituent character (1.5 / foo.bar are not dot markers) and is not in the table."
  (declare (optimize (speed 3) (safety 1)) (type string text) (type fixnum i n))
  (let ((j i))
    (declare (type fixnum j))
    (loop while (< j n) do
      (let ((c (schar text j)))
        (cond
          ((char= c #\\) (incf j 2))
          ((char= c #\|)
           (incf j)
           (loop while (< j n) do
             (let ((d (schar text j)))
               (cond ((char= d #\\) (incf j 2))
                     ((char= d #\|) (incf j) (return))
                     (t (incf j))))))
          ((%delimiter-p c) (return))
          (t (incf j)))))
    j))

(defun %scan-syntax (text)
  "Return a read-syntax error list ((kind . index) ...), kind ∈ :dot :label; NIL when there are no errors.
:dot  = illegal dot context (stray dot at top level / multiple dots in one level / no element before the dot / no element after the dot / multiple elements after the dot /
        dotted pair inside a #(...) vector);
:label = #n# references an undefined #n= label (labels are scoped to the top-level form and expire when the form ends).
Does not check paren balance or string/comment closure — %scan handles those; this layer does not report them again.
Known limits: #nA(...) arrays are treated as ordinary lists (no dotted-pair or rank/dimension checks); #+/#- unselected branches are scanned as usual;
package existence, #S structures, and circular-structure resolution depend on environment state; this layer checks none of them."
  (declare (optimize (speed 3) (safety 1)) (type string text))
  (let ((n (length text)) (i 0) (state 0) (cdepth 0)
        (stack nil) (labels nil) (errors nil))
    (declare (type fixnum n i state cdepth) (type list stack labels errors))
    (labels ((push-err (kind idx) (push (cons kind idx) errors))
           (element (idx)
             ;; A complete element ended: count it in its enclosing level; if already at top level, the form is fully read and the label scope ends.
             ;; :bad = this level already reported an error; do not report follow-on symptoms again (one error per level, easier to locate).
             (if stack
                 (let ((cell (car stack)))
                   (cond ((eq (cdr cell) :bad))
                         ((eq (cdr cell) t) (setf (cdr cell) :done))
                         ((eq (cdr cell) :done)
                          (push-err :dot idx) (setf (cdr cell) :bad))
                         (t (incf (the fixnum (car cell))))))
                 (setf labels nil)))
           (dot-marker (idx)
             (cond ((null stack) (push-err :dot idx))
                   ((eq (cdr (car stack)) :bad))
                   ((cdr (car stack))
                    (push-err :dot idx) (setf (cdr (car stack)) :bad))
                   ((zerop (the fixnum (car (car stack))))
                    (push-err :dot idx) (setf (cdr (car stack)) :bad))
                   (t (setf (cdr (car stack)) t))))
           (open-level (&optional (init nil)) (push (cons 0 init) stack))
           (close-level (idx)
             (when stack
               (let ((cell (pop stack)))
                 (when (eq (cdr cell) t) (push-err :dot idx))
                 (element idx)))))
      (loop while (< i n) do
        (let ((c (schar text i)))
          (cond
            ((= state 0)
             ;; State dispatch uses character keys: same-corpus benchmarks LW 880ms vs table 1028ms, SBCL 511 vs 522 (within noise).
             (case c
               (#\; (setf state 1) (incf i))
               (#\#
                (if (< (1+ i) n)
                    (let ((d (schar text (1+ i))))
                      (cond
                        ((char= d #\|) (setf state 2 cdepth 1) (incf i 2))
                        ((char= d #\\)
                         (incf i 2)
                         (when (< i n)
                           (if (alpha-char-p (schar text i))
                               (loop while (and (< i n)
                                                (let ((ch (schar text i)))
                                                  (or (alphanumericp ch)
                                                      (char= ch #\-) (char= ch #\_))))
                                     do (incf i))
                               (incf i)))
                         (element i))
                        ;; #. read-time evaluation: this layer does not check its contents; skip the marker itself so '.' is not mistaken for a dot marker
                        ((char= d #\.) (incf i 2))
                        ;; #(...) vector: dotted pairs are not allowed, so this level starts in the "dots forbidden" state
                        ((char= d #\() (open-level :vec) (incf i 2))
                        (t
                         (let ((j (1+ i)))
                           (declare (type fixnum j))
                           (loop while (and (< j n) (digit-char-p (schar text j)))
                                 do (incf j))
                           (cond
                             ((and (> j (1+ i)) (< j n) (char= (schar text j) #\=))
                              (push (subseq text (1+ i) j) labels)
                              (setf i (1+ j)))
                             ((and (> j (1+ i)) (< j n) (char= (schar text j) #\#))
                              (unless (member (subseq text (1+ i) j) labels :test #'string=)
                                (push-err :label i))
                              (setf i (1+ j))
                              (element i))
                             ((and (> j (1+ i)) (< j n) (alpha-char-p (schar text j)))
                              (setf i (1+ j)))
                             (t (incf i)))))))
                    (incf i)))
               (#\" (setf state 3) (incf i))
               (#\| (setf state 4) (incf i))
               (#\( (open-level) (incf i))
               (#\) (close-level i) (incf i))
               ;; Whitespace and prefix macros ' ` , are treated alike: skip; the prefix macro itself is not an element, only the form after it counts
               ((#\Space #\Tab #\Newline #\Return #\Page #\Linefeed #\' #\` #\,)
                (incf i))
               (t
                (let ((j (%token-end text i n)))
                  (if (and (= (- j i) 1) (char= (schar text i) #\.))
                      (dot-marker i)
                      (element j))
                  (setf i j)))))
            ((= state 1)
             (let ((j (position #\Newline text :start i)))
               (setf i (if j (1+ j) n) state 0)))
            ((= state 2)
             (cond
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (incf cdepth) (incf i 2))
               ((and (char= c #\|) (< (1+ i) n) (char= (schar text (1+ i)) #\#))
                (decf cdepth) (incf i 2)
                (when (zerop cdepth) (setf state 0)))
               (t (incf i))))
            ((= state 3)
             (cond ((char= c #\\) (incf i 2))
                   ((char= c #\") (setf state 0) (incf i) (element i))
                   (t (incf i))))
            (t
             (cond ((char= c #\\) (incf i 2))
                   ((char= c #\|) (setf state 0) (incf i) (element i))
                   (t (incf i)))))))
      (nreverse errors))))

(defun scan-syntax (text)
  "Scan CL source for read-syntax errors (dot context / #n= #n# labels); return ((kind . index) ...).
kind ∈ :dot :label; index is a 0-based character offset. Complements scan: scan handles paren/string/comment closure,
this function handles token-level read syntax. Neither checks form syntax (special-form argument counts, binding shapes, etc.).
Purely lexical, zero environment state; results are deterministic and reproducible; no repairs are made."
  (%scan-syntax text))