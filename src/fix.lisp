;;;; fix.lisp — parinfer-style indent-mode minimal paren repair.
;;;; Strategy: delete extra ')' within lines (stack underflow); at top-level form boundaries (structural line, indent 0, opener at col 0)
;;;; close leftover openers at the end of the previous code line; **dedent boundaries** (structural line indent <= column of some unclosed opener)
;;;; close too — mid-file missing closers are thus repaired at the defect site rather than at EOF; EOF closes the remainder. No per-line auto-close
;;;; (real CL indentation is irregular; per-line parinfer would wrongly delete legitimate closers). Dedent candidates must pass the double guard of
;;;; "no more deletions of existing closers, no more orphan indented forms", else fall back to pure top-level candidates (same-column binding continuation lines are not boundaries).
;;;; %scan gates before and after repair; if the re-check is still unbalanced, revert to the original text; string/block-comment/vertical-bar errors refuse repair.
(in-package #:cl-paren-fix)

;;; ---- Lexical scan: paren events + per-line metadata ----

(defun %tokenize (text)
  "Return (values events lines nlines).
events: ((:open|:close abs-idx line-0 col-0) ...) real parens only.
lines: per line (indent code-end starts-nonnormal-p has-code-p); indent=-1 means a blank line."
  (let* ((n (length text))
         (i 0) (state 0) (depth 0)
         (line 0) (line-start 0)
         (events nil)
         (lines (list (list -1 0 nil nil)))
         (cur (first lines)))
    (flet ((set-indent (idx)
             (when (= (first cur) -1)
               (setf (first cur) (- idx line-start))))
           (mark-code (end-idx)
             (setf (second cur) end-idx)
             (setf (fourth cur) t))
           (newline (idx)
             (setf line (1+ line) line-start (1+ idx))
             (setf cur (list -1 (1+ idx) (or (= state 2) (= state 3)) nil))
             (push cur lines)))
      (loop while (< i n) do
        (let ((c (schar text i)))
          (cond
            ((= state 0)
             (cond
               ((char= c #\Newline) (newline i) (incf i))
               ((member c '(#\Space #\Tab #\Return)) (incf i))
               ((char= c #\;)
                (set-indent i)
                (let ((j (position #\Newline text :start i)))
                  (setf i (if j j n))))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (set-indent i) (setf state 2 depth 1) (incf i 2))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\\))
                (set-indent i) (incf i 2)
                (when (< i n)
                  (if (alpha-char-p (schar text i))
                      (loop while (and (< i n)
                                       (let ((ch (schar text i)))
                                         (or (alphanumericp ch) (char= ch #\-) (char= ch #\_))))
                            do (incf i))
                      (incf i)))
                (mark-code i))
               ((char= c #\") (set-indent i) (setf state 3) (incf i))
               ((char= c #\|) (set-indent i) (setf state 4) (incf i))
               ((char= c #\\) (set-indent i) (incf i 2) (mark-code i))
               ((char= c #\()
                (set-indent i)
                (push (list :open i line (- i line-start)) events)
                (mark-code (1+ i)) (incf i))
               ((char= c #\))
                (set-indent i)
                (push (list :close i line (- i line-start)) events)
                (mark-code (1+ i)) (incf i))
               (t (set-indent i) (incf i)
                  (loop while (and (< i n)
                                   (let ((ch (schar text i)))
                                     (not (or (member ch '(#\Space #\Tab #\Return #\Newline
                                                           #\( #\) #\" #\; #\| #\\))
                                              (and (char= ch #\#) (< (1+ i) n)
                                                   (member (schar text (1+ i))
                                                           '(#\| #\\) :test #'char=))))))
                        do (incf i))
                  (mark-code i))))
            ((= state 1)
             (let ((j (position #\Newline text :start i)))
               (setf i (if j j n) state 0)))
            ((= state 2)
             (cond
               ((char= c #\Newline) (newline i) (incf i))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (incf depth) (incf i 2))
               ((and (char= c #\|) (< (1+ i) n) (char= (schar text (1+ i)) #\#))
                (decf depth) (incf i 2)
                (when (zerop depth) (setf state 0) (mark-code i)))
               (t (incf i))))
            ((= state 3)
             (cond
               ((char= c #\Newline) (newline i) (incf i))
               ((char= c #\\) (incf i 2))
               ((char= c #\") (setf state 0) (incf i) (mark-code i))
               (t (incf i))))
            (t
             (cond
               ((char= c #\\) (incf i 2))
               ((char= c #\|) (setf state 0) (incf i) (mark-code i))
               (t (incf i)))))))
      (values (nreverse events) (nreverse lines) (1+ line)))))

;;; ---- indent-mode minimal repair: generate insert/delete edits ----

(defun %repair (events lines nlines &key (dedent t))
  "Return (values inserts deletes orphans). inserts: (abs-idx . count); deletes: list of abs-idx;
orphans: count of \"structural-line openers with indent>0 appearing while the stack is already empty\" — the signal that
early closing at dedent boundaries squeezes subsequent legitimate forms into orphan top-level forms; used by fix-text to pick the better candidate.
When dedent=t, also close at \"dedent boundaries\" (this line's indent <= column of an unclosed opener);
when dedent=nil, fall back to the pure top-level-boundary + EOF strategy, for fix-text's \"no extra deletions, no extra orphans\" comparison."
  (let ((ev-by-line (make-array nlines :initial-element nil))
        (stack nil)
        (inserts nil)
        (deletes nil)
        (orphans 0)
        (last-code nil))
    (dolist (e events)
      (push e (aref ev-by-line (third e))))
    (loop for ln from 0 below nlines do
      (let ((info (nth ln lines))
            (evs (nreverse (aref ev-by-line ln))))
        (let ((indent (first info))
              (code-end (second info))
              (structural (and (not (third info)) (>= (first info) 0))))
          (when (and evs structural (zerop indent) stack
                     (eq (first (first evs)) :open)
                     (zerop (fourth (first evs))))
            (loop while stack do
              (pop stack)
              (push (cons (or last-code code-end) 1) inserts)))
          (when (and dedent structural (fourth info) stack)
            (loop while (and stack (<= indent (cdar stack))) do
              (pop stack)
              (push (cons (or last-code code-end) 1) inserts)))
          (when (and structural (fourth info) (null stack) (plusp indent)
                     evs (eq (first (first evs)) :open))
            (incf orphans))
          (dolist (e evs)
            (if (eq (first e) :open)
                (push (cons (second e) (fourth e)) stack)
                (if stack
                    (pop stack)
                    (push (second e) deletes))))
          (when (fourth info)
            (setf last-code code-end)))))
    (loop while stack do
      (pop stack)
      (push (cons (or last-code 0) 1) inserts))
    (values inserts deletes orphans)))

(defun %apply-edits (text inserts deletes)
  (let ((ins (make-hash-table :test 'eql))
        (del (make-hash-table :test 'eql))
        (n (length text)))
    (dolist (p inserts) (incf (gethash (car p) ins 0) (cdr p)))
    (dolist (i deletes) (setf (gethash i del) t))
    (with-output-to-string (o)
      (loop for i from 0 below n do
        (let ((k (gethash i ins)))
          (when k (loop repeat k do (write-char #\) o))))
        (unless (gethash i del)
          (write-char (schar text i) o)))
      (let ((k (gethash n ins)))
        (when k (loop repeat k do (write-char #\) o)))))))

(defun %read-text (path)
  "Read the whole file as a string in UTF-8, preserving original newlines (read-sequence, no line normalization)."
  (with-open-file (s path :direction :input :external-format :utf-8)
    (with-output-to-string (o)
      (let ((buf (make-string 4096)))
        (loop for n = (read-sequence buf s)
              while (plusp n)
              do (write-string buf o :end n))))))

;;; ---- Public interface ----

(defun fix-text (text)
  "Repair paren imbalance in CL source text. Return (values fixed-text changes).
Balanced input is returned as-is with changes=NIL; string/block-comment/vertical-bar errors → refuse repair (original text + SKIP note);
if the post-repair re-check is still unbalanced → revert to the original text (FAIL note). changes is a list of edit descriptions for review.
Strategy: delete extra ')'; close at top-level form boundaries; **close at dedent boundaries** (structural line indent <= column of some unclosed
opener → that opener is closed at the end of the previous code line); EOF closes the remainder. A dedent candidate is adopted only when both
its \"deletions of existing closers\" and its \"orphan indented forms\" counts are no greater than the pure top-level candidate's — closers the author wrote
are more trustworthy than indentation, and same-column binding continuation lines (e.g. (let* ((a 1) followed by (b 2)) at the same column on the next line)
are not boundaries; closing early would absorb the gap in place and squeeze subsequent legitimate forms into orphan top-level forms.
Capability limits: wrong closer counts at the end are guaranteed to be restored exactly; mid-file missing closers are inferred from indentation boundaries,
with no guarantee of recovering the originally intended structure — review the diff after repair."
  (let ((errs (%scan text)))
    (cond
      ((null errs) (values text nil))
      ((some (lambda (e) (member (car e) '(:string :block :bar))) errs)
       (values text (list "SKIP: string/block-comment/vertical-bar errors must be fixed by hand")))
      (t
       (multiple-value-bind (events lines nlines) (%tokenize text)
         (declare (ignore nlines))
         (let* ((nl (length lines))
                (cand (multiple-value-list (%repair events lines nl)))
                (base (multiple-value-list (%repair events lines nl :dedent nil)))
                (use-dedent (and (<= (length (second cand)) (length (second base)))
                                 (<= (third cand) (third base))))
                (inserts (first (if use-dedent cand base)))
                (deletes (second (if use-dedent cand base)))
                (fixed (%apply-edits text inserts deletes)))
           (if (%scan fixed)
               (values text (list "FAIL: re-check after repair still unbalanced; reverted to original text"))
               (values fixed
                       (append (mapcar (lambda (p) (format nil "INSERT ~D ')' @~D" (cdr p) (car p)))
                                       inserts)
                               (mapcar (lambda (i) (format nil "DELETE ')' @~D" i)) deletes))))))))))

(defun fix-file (path &key dry-run)
  "Read file → repair → (when not dry-run and changed) write back in UTF-8. Return (values changed-p changes).
dry-run=t previews only, without writing to disk."
  (let ((text (%read-text path)))
    (multiple-value-bind (fixed changes) (fix-text text)
      (let ((changed (not (string= fixed text))))
        (when (and changed (not dry-run))
          (with-open-file (s path :direction :output :if-exists :supersede
                                  :external-format :utf-8)
            (write-string fixed s)))
        (values changed changes)))))