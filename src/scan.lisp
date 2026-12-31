;;;; scan.lisp — CL 感知括号/字符串/注释扫描器（与检查器同源状态机，自包含）。
;;;; 状态: 0 normal 1 line-comment 2 nested #| |# 3 string 4 |bar|。仅 ( ) 是定界符。
(in-package #:cl-paren-fix)

(defun %scan (text)
  "返回错误列表 ((kind . index) ...)。kind: :extra :unclosed :string :block :bar。
:extra=多余 ')'；:unclosed=到 EOF 仍未闭合的 '('（最内层在前）；
:string/:block/:bar=对应结构未闭合。平衡输入返回 NIL。"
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
             ;; 字符键 case 是双实现折中：vs v0.4.0 的 char= 链 SBCL 403→359 / LW 468→401；
             ;; 查表分派虽 SBCL 284 更快，但 LW 退化到 675，故表只用于 %token-end 定界符判定。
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
  "扫描 CL 源码文本，返回错误列表 ((kind . index) ...)；平衡返回 NIL。
kind ∈ :extra :unclosed :string :block :bar。index 为 0 基字符偏移。"
  (%scan text))

(defun balanced-p (text)
  "文本括号/字符串/注释是否全部闭合（无错误）。"
  (null (%scan text)))