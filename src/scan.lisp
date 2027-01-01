;;;; scan.lisp — CL-aware paren/string/comment scanner (same state machine as the checker, self-contained).
;;;; States: 0 normal 1 line-comment 2 nested #| |# 3 string 4 |bar|. Only ( ) are delimiters.
(in-package #:cl-paren-fix)

(defun %scan (text)
  "Return an error list ((kind . index) ...). kind: :extra :unclosed :string :block :bar.
:extra = extra ')'; :unclosed = '(' still open at EOF (innermost first);
:string/:block/:bar = the corresponding construct is unclosed. Balanced input returns NIL."
  (declare (optimize (speed 3) (safety 1)) (type string text))
  (let ((n (length text))
        (i 0)
        (state 0)
        (depth 0)
        (start 0)
        (stack nil)
        (errors nil))
    (declare (type fixnum n i state depth start) (type list stack errors))
    (flet ((push-err (kind idx) (push (cons kind idx) errors)))
      (loop while (< i n) do
        (let ((c (schar text i)))
          (cond
            ((= state 0)
             ;; Character-keyed case is a two-implementation compromise: vs v0.4.0's char= chain, SBCL 403→359 / LW 468→401;
             ;; table dispatch is faster on SBCL (284) but LW regresses to 675, so the table is only used for %token-end delimiter checks.
             (case c
               (#\; (setf state 1) (incf i))
               (#\#
                (if (< (1+ i) n)
                    (let ((d (schar text (1+ i))))
                      (cond
                        ((char= d #\|) (setf state 2 depth 1 start i) (incf i 2))
                        ((char= d #\\)
                         (incf i 2)
                         (when (< i n)
                           (if (alpha-char-p (schar text i))
                               (loop while (and (< i n)
                                                (let ((ch (schar text i)))
                                                  (or (alphanumericp ch)
                                                      (char= ch #\-) (char= ch #\_))))
                                     do (incf i))
                               (incf i))))
                        (t (incf i))))
                    (incf i)))
               (#\" (setf state 3 start i) (incf i))
               (#\| (setf state 4 start i) (incf i))
               (#\\ (incf i 2))
               (#\( (push i stack) (incf i))
               (#\)
                (if stack (pop stack) (push-err :extra i))
                (incf i))
               (t (incf i))))
            ((= state 1)
             (let ((j (position #\Newline text :start i)))
               (setf i (if j (1+ j) n) state 0)))
            ((= state 2)
             (cond
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (incf depth) (incf i 2))
               ((and (char= c #\|) (< (1+ i) n) (char= (schar text (1+ i)) #\#))
                (decf depth) (incf i 2)
                (when (zerop depth) (setf state 0)))
               (t (incf i))))
            ((= state 3)
             (cond ((char= c #\\) (incf i 2))
                   ((char= c #\") (setf state 0) (incf i))
                   (t (incf i))))
            (t
             (cond ((char= c #\\) (incf i 2))
                   ((char= c #\|) (setf state 0) (incf i))
                   (t (incf i)))))))
      (cond ((= state 2) (push-err :block start))
            ((= state 3) (push-err :string start))
            ((= state 4) (push-err :bar start)))
      (dolist (idx stack) (push-err :unclosed idx))
      (nreverse errors))))

(defun scan (text)
  "Scan CL source text; return an error list ((kind . index) ...); NIL when balanced.
kind ∈ :extra :unclosed :string :block :bar. index is a 0-based character offset."
  (%scan text))

(defun balanced-p (text)
  "Whether all parens/strings/comments in the text are closed (no errors)."
  (null (%scan text)))