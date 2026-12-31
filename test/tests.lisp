;;;; tests.lisp — cl-paren-fix 回归测试。运行: (cl-paren-fix-test:run-tests) → 失败数。
;;;; 或经 ASDF: (asdf:test-system :cl-paren-fix)。无顶层 quit（热重载安全）。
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

;;; 结构指纹：真括号事件相对「空白折叠骨架」的偏移序列。
;;; 修复只增删括号 ⇒ 骨架不变，故指纹全等 = 结构还原（平衡门查不出「平衡但结构错」）。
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
  (format t "~&--- 合成精确用例 ---~%")
  (%expect "缺 defun 尾闭"
           "(defun foo (x)
  (+ x 1)
"
           "(defun foo (x)
  (+ x 1))
")
  (%expect "多余尾闭删除" "(+ 1 2))" "(+ 1 2)")
  (%expect "平衡不动"
           "(defun foo (x)
  (+ x 1))
"
           "(defun foo (x)
  (+ x 1))
")
  (%expect "字符串内括号忽略"
           "(defun f ()
  \"(a(b)c)\")
"
           "(defun f ()
  \"(a(b)c)\")
")
  (%expect "字符字面量 #\\( #\\) 忽略" "(list #\\( #\\))" "(list #\\( #\\))")
  (%expect "块注释内括号忽略"
           "#| (foo |#
(+ 1 2)
"
           "#| (foo |#
(+ 1 2)
")
  (%expect "尾注释前补闭"
           "(defun f ()
  (+ 1 2) ; note
"
           "(defun f ()
  (+ 1 2)) ; note
")
  (%expect "嵌套缺外层尾闭 EOF 补"
           "(defun f ()
  (let ((x 1))
    (+ x 1))
"
           "(defun f ()
  (let ((x 1))
    (+ x 1)))
")
  (%expect "向量字面量 #(...) 平衡"
           "(let ((m #(1 2 3)))
  m)
"
           "(let ((m #(1 2 3)))
  m)
")
  ;; 字符串错误拒修
  (let ((bad "(defun f ()
  \"unterminated)
"))
    (multiple-value-bind (fixed changes) (fix-text bad)
      (%ck "未闭字符串拒修(原文返回)"
           (and (string= fixed bad) (some (lambda (c) (search "SKIP" c)) changes))))))

(defun %corpus ()
  (format t "~&--- 库自身源码变异测试 ---~%")
  (let ((files (append (directory (merge-pathnames "src/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "examples/*.lisp" (asdf:system-source-directory :cl-paren-fix))))))
    (dolist (f files)
      (let* ((path (namestring f)) (name (file-namestring f)) (text (%read path)))
        (if (not (balanced-p text))
            (%ck (format nil "原始平衡 ~A" name) nil)
            (progn
              (multiple-value-bind (fixed changes) (fix-text text)
                (%ck (format nil "B 平衡不动 ~A" name) (and (string= fixed text) (null changes))))
              (let ((idx (%last-closer text)))
                (when idx
                  (let* ((broken (%del-at text idx)) (fixed (fix-text broken)))
                    (%ck (format nil "C 删尾闭精确还原 ~A" name)
                         (and (not (balanced-p broken)) (string= fixed text)
                              (balanced-p fixed) (string= (%skeleton fixed) (%skeleton text)))))
                  (let* ((broken (%add-after text idx)) (fixed (fix-text broken)))
                    (%ck (format nil "D 加尾闭精确还原 ~A" name)
                         (and (not (balanced-p broken)) (string= fixed text)
                              (balanced-p fixed) (string= (%skeleton fixed) (%skeleton text)))))))))))))

(defun %midfile ()
  (format t "~&--- 中段缺闭 / 缩进回退精确用例 ---~%")
  ;; 2026-12-31 实证缺陷：lambda 未闭 → trades 被吸进 lambda 体。
  ;; 旧策略把 ')' 补到 EOF（平衡但结构错）；缩进回退须补在缺陷处。
  (%expect "中段 lambda 缺闭→补在缺陷处"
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
  (%expect "中段缺闭+后随顶层 defun→不得补到 EOF"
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
  ;; 同列对齐的绑定续行不是缩进回退边界：提前闭合会把 EOF 缺口就地吸收，
  ;; 使 (b 2) 掉出 let*、(+ a b) 成孤儿顶层形式 → 双闸须退回纯顶层候选。
  (%expect "同列对齐绑定续行+末尾缺闭→精确还原"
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
  (%expect "lambda 实参续行缺尾闭→精确还原"
           "(defun sort-by-first (xs)
  (sort (copy-list xs)
        (lambda (x y) (< (first x) (first y))))
"
           "(defun sort-by-first (xs)
  (sort (copy-list xs)
        (lambda (x y) (< (first x) (first y)))))
")
  (%expect "同列对齐绑定平衡不动"
           "(let* ((a 1)
      (b 2))
  (+ a b))
"
           "(let* ((a 1)
      (b 2))
  (+ a b))
"))

(defun %mid-mutation ()
  (format t "~&--- 中段闭括号变异（结构还原率 + 不得差于纯顶层策略）---~%")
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
                             (%ck (format nil "M 中段删闭 ~A@~D 平衡+骨架+不差于纯顶层" name idx)
                                  (and (balanced-p fixed)
                                       (string= (%skeleton fixed) (%skeleton text))
                                       (or (not (string= base-fixed text))
                                           (string= fixed text)))))))))))))
    (let ((rate (* 100.0d0 (/ restored (max 1 tot)))))
      (format t "~&中段变异 ~D 例：结构还原 ~D (~,1F%)~%" tot restored rate)
      (%ck (format nil "中段结构还原率 >= 50%（实测 ~,1F%）" rate) (>= rate 50.0d0)))))

(defun %syntax ()
  (format t "~&--- 读语法层：点上下文 / #n= #n# 标签 ---~%")
  (labels ((sx (text) (mapcar #'car (scan-syntax text)))
           (is (label text kinds) (%ck label (equal (sx text) kinds))))
    ;; 点上下文：非法
    (is "S 一层两点" "(a . b . c)" '(:dot))
    (is "S 顶层孤立点" "." '(:dot))
    (is "S 点前无元素" "( . a)" '(:dot))
    (is "S 点后无元素" "(a . )" '(:dot))
    (is "S 点后多元素" "(a . b c)" '(:dot))
    (is "S 向量内点对" "#(1 . 2)" '(:dot))
    ;; 点上下文：合法 / 不得误报
    (is "S 合法点对" "(a . b)" nil)
    (is "S 普通列表" "(a b c)" nil)
    (is "S 浮点不是点" "(1.5 0.5 .5)" nil)
    (is "S 符号内点" "(foo.bar cl:*x*)" nil)
    (is "S 双点是符号" "(a .. b)" nil)
    (is "S 字符串内点" "\".\"" nil)
    (is "S 行注释内点" "; ." nil)
    (is "S 块注释内点" "#| . |#" nil)
    (is "S 字符字面量点" "(list #\\.)" nil)
    (is "S 竖线符号内点" "(list |.|)" nil)
    (is "S 向量合法" "#(1 2 3)" nil)
    (is "S 嵌套点对" "(let ((a '(1 . 2))) a)" nil)
    (is "S #. 不误报点" "#.(+ 1 2)" nil)
    (is "S quote 前缀" "'(a . b)" nil)
    (is "S 反引号+逗号" "`(a ,b . c)" nil)
    ;; 标签
    (is "S 未定义引用" "#1#" '(:label))
    (is "S 仅定义" "#1=(a b)" nil)
    (is "S 同形式内定义后引用" "(#1=(a) #1#)" nil)
    (is "S 跨顶层形式引用失效" "#1=(a) #1#" '(:label))
    (is "S 先引用后定义" "(#1# #1=(a))" '(:label))
    (is "S 编号不符" "#2=(a) #1#" '(:label))
    (is "S 数组 dispatch 不误报" "#2A((1 2) (3 4))" nil)
    (is "S 基数/复数 dispatch 不误报" "(list #b101 #x1f #o17 #c(1 2))" nil))
  ;; 架构约束：新层不得改变旧语义（修复门与变异基准全建立在旧语义上）
  (%ck "S balanced-p 对点错仍 T" (balanced-p "(a . b . c)"))
  (%ck "S scan 对点错仍 NIL" (null (scan "(a . b . c)")))
  (%ck "S fix-text 不动点错文本"
       (string= (fix-text "(a . b . c)") "(a . b . c)"))
  (%ck "S balanced-p 对标签错仍 T" (balanced-p "#1#"))
  ;; 库自身源码必须零读语法错（否则钩子会误阻断真实开发）
  (let ((files (append (directory (merge-pathnames "src/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "examples/*.lisp" (asdf:system-source-directory :cl-paren-fix)))
                       (directory (merge-pathnames "test/*.lisp" (asdf:system-source-directory :cl-paren-fix))))))
    (dolist (f files)
      (let ((text (%read (namestring f))))
        (%ck (format nil "S 库源码零读语法错 ~A" (file-namestring f))
             (null (scan-syntax text)))))))

(defun %delims ()
  (format t "~&--- 定界符分派表 ---~%")
  (let* ((tbl cl-paren-fix::*delim-table*)
         (spec (append (mapcar #'code-char '(32 9 10 13 12))
                       '(#\' #\` #\, #\( #\) #\" #\| #\; #\# #\\)))
         (want (make-array 128 :element-type 'fixnum :initial-element 0)))
    (dolist (c spec)
      (setf (aref want (char-code c)) 1))
    (%ck "D 表为 128 项 (simple-array fixnum 1)"
         (and (= (length tbl) 128) (typep tbl '(simple-array fixnum 1))))
    (%ck "D 全 ASCII 表值与声明 spec 逐字符全等"
         (loop for k from 0 below 128 always (= (aref tbl k) (aref want k))))
    (%ck "D %delimiter-p 与表一致（全 ASCII）"
         (loop for k from 0 below 128
               always (eq (cl-paren-fix::%delimiter-p (code-char k))
                          (= (aref want k) 1))))
    (%ck "D 非 ASCII 一律 NIL＝普通字符"
         (loop for k in '(128 200 955 20013 65533)
               never (cl-paren-fix::%delimiter-p (code-char k))))
    ;; '.' 必须留在表外，否则 1.5 / foo.bar 会被当成点标记
    (%ck "D #\\. 是构成字符（不在表内）" (not (cl-paren-fix::%delimiter-p #\.)))
    ;; 穷举全 ASCII 单字符，期望值由规格独立推出（不参照实现）
    (%ck "D 全 ASCII 单字符 balanced-p 与规格一致"
         (loop for k from 0 below 128
               for c = (code-char k)
               for expect = (not (member c '(#\( #\) #\" #\|)))
               always (eq (balanced-p (string c)) expect)))
    (%ck "D 全 ASCII 单字符 scan-syntax 只在孤立 '.' 报错"
         (loop for k from 0 below 128
               for c = (code-char k)
               for errs = (scan-syntax (string c))
               always (if (char= c #\.)
                          (equal errs '((:dot . 0)))
                          (null errs))))))

(defun %check-hook ()
  (format t "~&--- 检查+自动修复钩子层 ---~%")
  (let ((tmp (merge-pathnames "cl-paren-fix-check-tmp.lisp" (uiop:temporary-directory))))
    (flet ((put (s)
             (with-open-file (o tmp :direction :output :if-exists :supersede
                              :external-format :utf-8)
               (write-string s o))))
      (put "(defun a (x)
  (+ x 1)
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "缺闭→:fixed+AUTOFIXED+INSERT"
             (and (eq status :fixed) (search "AUTOFIXED" body) (search "INSERT" body))))
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (declare (ignore body))
        (%ck "修复后幂等→:ok" (eq status :ok)))
      (put "(+ 1 2))
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "多闭→:fixed+DELETE" (and (eq status :fixed) (search "DELETE" body))))
      (put "(defun f ()
  \"unterminated)
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "字符串拒修→:fail 保留原文"
             (and (eq status :fail) (search "拒修" body))))
      (put "(defun f (x)
  (cons x '(a . b . c)))
")
      (multiple-value-bind (status body) (cl-paren-fix:check-and-fix (namestring tmp))
        (%ck "读语法错拒修→:fail + LISP-SYNTAX-FAIL"
             (and (eq status :fail) (search "LISP-SYNTAX-FAIL" body))))
      (%ck "读语法错原文未被改动"
           (string= (%read (namestring tmp))
                    "(defun f (x)
  (cons x '(a . b . c)))
"))
      (ignore-errors (delete-file tmp)))))

(defun run-tests ()
  "运行全部测试，返回失败数（0=全过）。"
  (setf *pass* 0 *fail* 0)
  (format t "~&=== cl-paren-fix 回归测试 ===~%")
  (%synthetic)
  (%midfile)
  (%syntax)
  (%delims)
  (%corpus)
  (%mid-mutation)
  (%check-hook)
  (format t "~&~%=== 汇总: ~D PASS / ~D FAIL ===~%" *pass* *fail*)
  (format t "~&~A~%" (if (zerop *fail*) "CL-PAREN-FIX-TEST-OK" "CL-PAREN-FIX-TEST-FAILED"))
  *fail*)