;;;; delims.lisp — 定界符分派表：char-code → 是否 token 定界符。
;;;; %token-end 原来每字符付两次 member（~14 次 eql），且 token 内每字符都付；
;;;; 查表一次取代。表由宏从声明式字符列表生成：加一个定界符＝改一行数据。
;;;; 表只用于定界符判定，不用于状态机分派——实测状态机用字符 case 更快（见下）。
;;;; 同料实测（92 文本 × 200 遍 × 3 轮取 min，syntax 层）：
;;;;   v0.4.0 双 member + char= 链   SBCL 884ms / LW 1567ms
;;;;   查表定界符 + 状态机查表 case  SBCL 522ms / LW 1028ms
;;;;   查表定界符 + 状态机字符 case  SBCL 511ms / LW  880ms  ← 采用
;;;;   定界符也用字符 case（全不用表）SBCL 554ms / LW  711ms（LW 更快但 SBCL 退化，弃）
;;;; 定档 safety 1：实测 safety 0/1/2/3 的差异落在噪声内（safety 0 反而最慢），而本库
;;;; 跑在编辑器热镜像钩子里，越界必须报条件而不是损坏内存，故保留边界检查。
(in-package #:cl-paren-fix)

(defmacro define-delimiter-table (var chars)
  "从定界符字符声明生成 128 项 fixnum 表：1＝定界符，0＝普通字符。
coerce 成 (simple-array fixnum 1)，让 aref 走专用数组访问而非通用序列分派。
只发一个 defparameter：重复定义同一特殊变量会被 LW 告警。"
  `(defparameter ,var
     (let ((tbl (make-array 128 :element-type 'fixnum :initial-element 0)))
       ,@(loop for ch in chars
               collect `(setf (aref tbl (char-code ,ch)) 1))
       (coerce tbl '(simple-array fixnum 1)))))

;;; 空白 + 前缀宏 ' ` , + 括号 + 引号 + 分号 + # + | + \。
;;; #\. 不在内：点是构成字符（1.5 / foo.bar 不是点标记）。
;;; | 与 \ 在 %token-end 的 cond 里先于本判定处理，列入表中不影响 token 边界。
(define-delimiter-table *delim-table*
  (#\Space #\Tab #\Newline #\Return #\Page #\Linefeed
   #\' #\` #\, #\( #\) #\" #\| #\; #\# #\\))

(declaim (type (simple-array fixnum 1) *delim-table*)
         (inline %delimiter-p))

(defun %delimiter-p (c)
  "c 是否 token 定界符；非 ASCII（char-code >= 128）一律 NIL＝普通字符。"
  (declare (optimize (speed 3) (safety 1)))
  (let ((k (char-code c)))
    (declare (type fixnum k))
    (and (< k 128) (/= (aref *delim-table* k) 0))))