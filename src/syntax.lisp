;;;; syntax.lisp — 确定性「读语法」检查层（点上下文 / #n= #n# 标签）。
;;;; 与 scan.lisp 同源词法状态机，但额外做 token 级校验。
;;;; 零依赖、零环境态：不碰 *readtable* / *package* / *features* / *read-eval*，
;;;; 因此免疫热镜像读宏污染，也不会因「包未加载」产生假阳性。
;;;; 职责边界：只报读语法错，不报括号平衡（那是 %scan），不做修复，不查形式语法
;;;; （defun/if/let/loop/format 的参数合法性属编译器职责，reader 本身也查不了）。
(in-package #:cl-paren-fix)

(defun %delimiter-p (c)
  "token 边界字符：空白 + 终止型宏字符。注意 #\. 是构成字符（1.5 / foo.bar 不是点标记）。"
  (or (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed))
      (member c '(#\( #\) #\" #\; #\# #\' #\` #\,))))

(defun %token-end (text i n)
  "从 i 起扫到 token 结束，返回结束偏移（不含）。处理 \\ 单转义与 |...| 多转义段。"
  (let ((j i))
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
  "返回读语法错误列表 ((kind . index) ...)，kind ∈ :dot :label；无错返回 NIL。
:dot  = 点上下文非法（顶层孤立点 / 一层多点 / 点前无元素 / 点后无元素 / 点后多元素 /
        #(...) 向量内出现点对）；
:label = #n# 引用了未定义的 #n= 标签（标签按顶层形式作用域，形式结束即失效）。
不检查括号平衡与字符串/注释闭合——那些由 %scan 负责，本层不重复报。
已知边界：#nA(...) 数组按普通列表处理（不查点对与秩/维数）；#+/#- 未选分支照常扫描；
包存在性、#S 结构、循环结构解析依赖环境态，本层一律不查。"
  (declare (type string text))
  (let ((n (length text)) (i 0) (state 0) (start 0) (cdepth 0)
        (stack nil) (labels nil) (errors nil))
    (declare (type fixnum n i state start cdepth) (type list stack labels errors))
    (labels ((push-err (kind idx) (push (cons kind idx) errors))
           (element (idx)
             ;; 一个完整元素结束：计入所在层；若已在顶层则该形式读完，标签作用域结束。
             ;; :bad = 本层已报过错，后续连带现象不再重复报（一层一条，便于定位）。
             (if stack
                 (let ((cell (car stack)))
                   (cond ((eq (cdr cell) :bad))
                         ((eq (cdr cell) t) (setf (cdr cell) :done))
                         ((eq (cdr cell) :done)
                          (push-err :dot idx) (setf (cdr cell) :bad))
                         (t (incf (car cell)))))
                 (setf labels nil)))
           (dot-marker (idx)
             (cond ((null stack) (push-err :dot idx))
                   ((eq (cdr (car stack)) :bad))
                   ((cdr (car stack))
                    (push-err :dot idx) (setf (cdr (car stack)) :bad))
                   ((zerop (car (car stack)))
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
             (cond
               ((char= c #\;) (setf state 1) (incf i))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (setf state 2 cdepth 1 start i) (incf i 2))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\\))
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
               ;; #. 读时求值：本层不检查其内容，跳过标记本身避免把 '.' 误判为点标记
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\.))
                (incf i 2))
               ;; #(...) 向量：不允许点对，故该层初始即「禁止点」状态
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\())
                (open-level :vec) (incf i 2))
               ((char= c #\#)
                (let ((j (1+ i)))
                  (loop while (and (< j n) (digit-char-p (schar text j))) do (incf j))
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
                    (t (incf i)))))
               ((char= c #\") (setf state 3 start i) (incf i))
               ((char= c #\|) (setf state 4 start i) (incf i))
               ((char= c #\() (open-level) (incf i))
               ((char= c #\)) (close-level i) (incf i))
               ;; 前缀宏自身不算元素，其后的形式才算
               ((member c '(#\' #\` #\,)) (incf i))
               ((%delimiter-p c) (incf i))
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
  "扫描 CL 源码的读语法错误（点上下文 / #n= #n# 标签），返回 ((kind . index) ...)。
kind ∈ :dot :label，index 为 0 基字符偏移。与 scan 互补：scan 管括号/字符串/注释闭合，
本函数管 token 级读语法。二者均不查形式语法（特殊形式参数个数、绑定形状等）。
纯词法、零环境态，结果确定可复现；不做任何修复。"
  (%scan-syntax text))