;;;; forms.lisp — 第三层「形式语法契约」检查（opt-in，默认关闭）。
;;;; 三层职责边界：
;;;;   一 scan        括号 / 字符串 / 注释闭合       纯词法、零环境态、可自动修复
;;;;   二 scan-syntax 点上下文 / #n= #n# 标签         纯词法、零环境态、只报告
;;;;   三 scan-forms  特殊形式与标准宏的参数契约      宿主 reader 读入后走契约、只报告
;;;; 本层与前两层完全解耦：不改 scan / scan-syntax / fix-text 的任何语义；
;;;; check-file / check-and-fix 默认不调用本层（须显式 :forms t 或 CLI --forms）。
;;;; 与第二层不同，本层不可避免地依赖环境态（包是否存在、宏是否已加载、*readtable*），
;;;; 故只作 opt-in 诊断，绝不参与自动修复。
;;;;
;;;; 安全与确定性措施：
;;;;   *read-eval* 绑 NIL —— 绝不执行被检文本里的 #.；含 #. 的形式跳过而非报错。
;;;;   读入用一次性 scratch 包 —— 不把文本里的符号 intern 进用户当前包。
;;;;   不做 macroexpand —— defun/when 本身是宏，展开后再查会吞掉错误；
;;;;   lambda 展开成 (function (lambda ...)) 会无限再展开。契约一律查原始形式。
;;;;   未知宏 / 未知特殊形式一律不下钻（语法未知，宁漏不假）。
;;;;   深度上限 200、节点预算 200000，病态输入不会挂死。
(in-package #:cl-paren-fix)

;;; ---- 上下文与报告 ----

(defstruct %fctx
  (errors nil :type list)
  (index 0 :type fixnum)
  (budget 200000 :type fixnum)
  (descend t))

;;; 遍历器互相递归，先前向声明消除编译期「未定义函数」告警。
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
  "真列表判定，带步数上限（循环结构不会挂死）。"
  (loop for tail = x then (cdr tail)
        for k from 0 below limit
        while (consp tail)
        finally (return (and (null tail) (< k limit)))))

(defun %arity (ctx op args min max)
  (let ((n (length args)))
    (cond ((< n min)
           (%ferr ctx :arity "~A 至少需要 ~D 个参数，实际 ~D 个" op min n) nil)
          ((and max (> n max))
           (%ferr ctx :arity "~A 至多需要 ~D 个参数，实际 ~D 个" op max n) nil)
          (t t))))

(defun %plain-sym (ctx x what)
  (or (symbolp x)
      (progn (%ferr ctx :shape "~A 必须是符号，实际 ~S" what (%clip-form x)) nil)))

(defun %fname (ctx x)
  (or (symbolp x)
      (and (consp x) (eq (first x) 'setf) (symbolp (second x)) (null (cddr x)))
      (progn (%ferr ctx :shape "函数名必须是符号或 (setf 符号)，实际 ~S"
                    (%clip-form x))
             nil)))

(defun %sym (ctx x what)
  "可绑定符号：排除关键字 / T / NIL / lambda 关键字 / 已定义常量。
双实现实测：LW 直接报错，SBCL 记入编译单元但不重新信号化——两者都视为错误。"
  (or (and (symbolp x) (not (keywordp x)) (not (null x)) (not (eq x t))
           (not (member x lambda-list-keywords)) (not (constantp x)))
      (progn (%ferr ctx :shape "~A 必须是可绑定的符号，实际 ~S" what (%clip-form x))
             nil)))

;;; ---- lambda 列表校验 ----

(defun %ll (ctx ll mode &optional (depth 0))
  "校验 lambda 列表。mode ∈ :ordinary（defun/lambda/flet）
:macro（defmacro/macrolet/destructuring-bind/deftype，允许 &whole &environment
&body、嵌套解构与点列表尾部）:generic（defgeneric/defmethod，必需参数可为
(变量 特化子)）。返回 T/NIL；错误以 :lambda-list 报告。宁宽勿严：拿不准的一律放行。"
  (when (>= depth 50)
    (%ferr ctx :lambda-list "lambda 列表嵌套过深（>50 层）")
    (return-from %ll nil))
  (let ((state 0) (rest-left 0) (names nil) (ok t) (steps 0) (tail ll))
    ;; state: 0 必需 1 &optional 2 &rest/&body 3 &key 4 &aux
    (labels ((bad (fmt &rest args)
               (setf ok nil) (apply #'%ferr ctx :lambda-list fmt args))
             (collect (x) (when (and (symbolp x) (/= state 4)) (push x names)))
             (var (x)
               (cond ((symbolp x) (collect x) (%sym ctx x "lambda 参数"))
                     ((and (eq mode :macro) (consp x)) (%ll ctx x :macro (1+ depth)))
                     (t (bad "非法 lambda 参数 ~S" (%clip-form x)) nil)))
             (entry (x lo hi)
               (cond
                 ((symbolp x) (collect x) (%sym ctx x "lambda 参数"))
                 ((and (%proper-list-p x) (<= lo (length x) hi))
                  (let ((head (first x)))
                    (cond ((symbolp head) (collect head) (%sym ctx head "lambda 参数"))
                          ;; &key ((:关键字 变量) 初值 supplied-p)：须先于嵌套解构判定
                          ((and (= state 3) (%proper-list-p head) (= (length head) 2)
                                (keywordp (first head)))
                           (collect (second head)) (%sym ctx (second head) "lambda 参数"))
                          ((and (eq mode :macro) (consp head))
                           (%ll ctx head :macro (1+ depth)))
                          (t (bad "非法 lambda 参数 ~S" (%clip-form x)) nil)))
                  (when (and (= (length x) 3) (third x))
                    (collect (third x)) (%sym ctx (third x) "supplied-p 参数"))
                  t)
                 (t (bad "非法 lambda 参数 ~S" (%clip-form x)) nil))))
      (loop while (and (consp tail) (< steps 10000)) do
        (incf steps)
        (let ((x (car tail)))
          (cond
            ((and (symbolp x) (member x lambda-list-keywords))
             (case x
               (&allow-other-keys
                (unless (= state 3) (bad "&allow-other-keys 只能出现在 &key 段内")))
               ((&whole &environment)
                (cond ((not (eq mode :macro))
                       (bad "~A 只在宏 lambda 列表中合法" x))
                      ((null (cdr tail)) (bad "~A 之后缺少参数" x))
                      (t (var (second tail)) (setf tail (cdr tail)))))
               (t
                (let ((ns (case x
                            (&optional 1) (&rest 2) (&body 2) (&key 3) (&aux 4)
                            (t nil))))
                  (cond ((null ns) (bad "未知 lambda 关键字 ~A" x))
                        ((< ns state) (bad "lambda 关键字 ~A 顺序错（出现在更后的段之后）" x))
                        ((= ns state) (bad "lambda 关键字 ~A 重复" x))
                        (t (setf state ns
                                 rest-left (if (= ns 2) 1 0))))))))
            ((= state 2)
             (cond ((plusp rest-left) (var x) (decf rest-left))
                   (t (bad "&rest/&body 之后只能有一个参数，多余 ~S" (%clip-form x)))))
            ((= state 0)
             (cond ((and (eq mode :generic) (%proper-list-p x) (= (length x) 2))
                    (collect (first x)) (%sym ctx (first x) "lambda 参数"))
                   (t (var x))))
            ((= state 1) (entry x 1 3))
            ((= state 3) (entry x 1 3))
            (t (entry x 1 2))))
        (setf tail (cdr tail)))
      (cond ((>= steps 10000) (bad "lambda 列表过长或为循环结构"))
            ;; 宏 lambda 列表允许点列表尾部（(a . b) 解构），其余模式必须真列表
            (tail (if (eq mode :macro)
                      (var tail)
                      (bad "lambda 列表必须是真列表，实际 ~S" (%clip-form ll)))))
      (let ((seen (make-hash-table :test 'eq)))
        (dolist (n names)
          (if (gethash n seen)
              (bad "lambda 参数重名：~A" n)
              (setf (gethash n seen) t))))
      ok)))

;;; ---- 绑定列表校验 ----

(defun %dup-check (ctx names what)
  "并行绑定里的重名是缺陷（实测 LW 对 do、SBCL 对 flet/labels/macrolet 告警）。
顺序绑定（let*/do*/prog*）的重名是合法的逐层遮蔽，不在此检查。"
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (n names)
      (when (symbolp n)
        (if (gethash n seen)
            (%ferr ctx :binding "~A 重名：~A" what n)
            (setf (gethash n seen) t))))))

(defun %let-bindings (ctx bindings &optional (parallel t))
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "let 绑定列表必须是真列表，实际 ~S" (%clip-form bindings))
    (return-from %let-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((symbolp b) (push b names) (%sym ctx b "let 绑定名"))
            ((and (%proper-list-p b) (<= 1 (length b) 2))
             (push (first b) names) (%sym ctx (first b) "let 绑定名"))
            (t (%ferr ctx :binding "非法 let 绑定 ~S（应为符号或 (符号 [初值])）"
                      (%clip-form b)))))
    (when parallel (%dup-check ctx names "let 绑定名"))))

(defun %fn-bindings (ctx bindings mode depth)
  "flet / labels / macrolet 的局部定义：(名字 lambda列表 . 体)。"
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "局部定义列表必须是真列表，实际 ~S" (%clip-form bindings))
    (return-from %fn-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((not (%proper-list-p b))
             (%ferr ctx :binding "局部定义必须是真列表 (名字 lambda列表 . 体)：~S"
                    (%clip-form b)))
            ((< (length b) 2)
             (%ferr ctx :binding "局部定义缺少 lambda 列表：~S" (%clip-form b)))
            (t (push (first b) names)
               (if (eq mode :macro)
                   (%plain-sym ctx (first b) "宏名")
                   (%fname ctx (first b)))
               (%ll ctx (second b) mode)
               (%walk-body (cddr b) ctx depth))))
    (%dup-check ctx names "局部定义名")))

(defun %var-list (ctx vars what)
  (unless (%proper-list-p vars)
    (%ferr ctx :binding "~A 必须是真列表，实际 ~S" what (%clip-form vars))
    (return-from %var-list nil))
  (dolist (v vars) (%sym ctx v what)))

(defun %do-bindings (ctx bindings depth &optional (parallel t))
  "do/do* 绑定：符号 或 (变量 [初值 [步进]])。"
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "do 绑定列表必须是真列表，实际 ~S" (%clip-form bindings))
    (return-from %do-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((symbolp b) (push b names) (%sym ctx b "do 绑定名"))
            ((and (%proper-list-p b) (<= 1 (length b) 3))
             (push (first b) names)
             (%sym ctx (first b) "do 绑定名")
             (%walk (second b) ctx (1+ depth))
             (%walk (third b) ctx (1+ depth)))
            (t (%ferr ctx :binding "非法 do 绑定 ~S（应为符号或 (变量 [初值 [步进]])）"
                      (%clip-form b)))))
    (when parallel (%dup-check ctx names "do 绑定名"))))

(defun %prog-bindings (ctx bindings depth &optional (parallel t))
  "prog/prog* 绑定：符号 或 (变量 [初值])。"
  (unless (%proper-list-p bindings)
    (%ferr ctx :binding "prog 绑定列表必须是真列表，实际 ~S" (%clip-form bindings))
    (return-from %prog-bindings nil))
  (let ((names nil))
    (dolist (b bindings)
      (cond ((symbolp b) (push b names) (%sym ctx b "prog 绑定名"))
            ((and (%proper-list-p b) (<= 1 (length b) 2))
             (push (first b) names)
             (%sym ctx (first b) "prog 绑定名")
             (%walk (second b) ctx (1+ depth)))
            (t (%ferr ctx :binding "非法 prog 绑定 ~S" (%clip-form b)))))
    (when parallel (%dup-check ctx names "prog 绑定名"))))

(defun %clause-list (ctx clauses what min-len)
  (unless (%proper-list-p clauses)
    (%ferr ctx :binding "~A 必须是真列表，实际 ~S" what (%clip-form clauses))
    (return-from %clause-list nil))
  (dolist (c clauses)
    (unless (and (%proper-list-p c) (>= (length c) min-len))
      (%ferr ctx :binding "~A 的每个子句必须是含 ≥~D 个元素的真列表：~S"
             what min-len (%clip-form c)))))

(defun %with-binding (ctx binding what min-len &optional (parity nil))
  "with-* 宏的绑定列表：首元素是变量名，长度下限 min-len；
parity 作用于 (长度 - min-len)，要求关键字/值成对。"
  (cond ((not (%proper-list-p binding))
         (%ferr ctx :binding "~A 绑定必须是真列表，实际 ~S" what (%clip-form binding))
         nil)
        ((< (length binding) min-len)
         (%ferr ctx :binding "~A 绑定至少需要 ~D 个元素，实际 ~D" what min-len
                (length binding))
         nil)
        ((and parity (not (funcall parity (- (length binding) min-len))))
         (%ferr ctx :binding "~A 绑定的关键字/值必须成对：~S" what (%clip-form binding))
         nil)
        (t (%plain-sym ctx (first binding) (format nil "~A 绑定的变量名" what)))))

;;; ---- format 控制串 ----

(defparameter +format-directives+ "ASDBOXREFG$CW%&|_IT<>*?[]{}();^~P")

(defun %format-control (ctx control)
  "只查高置信度两项：指令字符白名单 + 迭代/条件/大小写/对齐四类指令的配对平衡。
前缀参数（数字 / v / V / # / '字符）与修饰符（: @）按语法跳过；双波浪号是字面波浪号；
波浪号后接换行是续行。控制串非字面量时本检查不适用（调用方负责）。"
  (let ((n (length control)) (i 0) (stack nil) (ok t))
    (labels ((bad (fmt &rest args) (setf ok nil) (apply #'%ferr ctx :shape fmt args)))
      (loop while (< i n) do
        (if (char/= (schar control i) #\~)
            (incf i)
            (let ((j (1+ i)))
              (cond
                ((>= j n) (bad "format 控制串以孤立的波浪号结尾") (setf i n))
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
                   ((>= j n) (bad "format 指令在波浪号之后未完成") (setf i n))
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
                         (bad "format 未知指令字符 ~S" (schar control j))
                         (setf i (1+ j)))
                        (t
                         (case d
                           ((#\[ #\{ #\( #\<) (push d stack))
                           ((#\] #\} #\) #\>)
                            (let ((want (case d (#\] #\[) (#\} #\{) (#\) #\() (#\> #\<))))
                              (cond ((null stack)
                                     (bad "format 多余的闭合指令 ~S" d))
                                    ((char/= (car stack) want)
                                     (bad "format 闭合指令 ~S 与开启指令 ~S 不匹配"
                                          d (car stack)))
                                    (t (pop stack))))))
                         (setf i (1+ j))))))))))))
      (when stack (bad "format 控制串有未闭合的迭代/条件/大小写/对齐指令"))
      ok)))

;;; ---- 形式遍历 ----

(defun %place-safe (form ctx depth)
  "位置语境入口：符号位置直接放行，其余按 place 走。"
  (if (symbolp form) nil (%walk form ctx (1+ depth) t)))

(defun %walk-body (forms ctx depth)
  (dolist (f forms)
    ;; 体开头的 declare 是声明不是调用；文档串是字符串原子，自然跳过。
    (unless (and (consp f) (eq (first f) 'declare))
      (%walk f ctx (1+ depth)))))

(defun %walk (form ctx depth &optional place-p)
  (when (or (>= depth 200) (<= (%fctx-budget ctx) 0))
    (return-from %walk nil))
  (decf (%fctx-budget ctx))
  (cond ((atom form) nil)
        ((not (%proper-list-p form))
         (%ferr ctx :shape "代码位置出现点对，不能作为形式：~S" (%clip-form form)) nil)
        (t (%walk-list form ctx depth place-p))))

(defun %walk-template (tpl ctx depth)
  "反引号模板：unquote / unquote-splicing 的参数是形式，其余按模板结构下钻。"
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
      ;; 位置（place）语境里的 (setf 访问式) 只有一个参数，不是调用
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
       (%ferr ctx :shape "运算符位置既不是符号也不是 lambda 形式：~S" (%clip-form op)))
      ;; 反引号模板：SBCL 读成 (sb-int:quasiquote 模板)，LW 读时已展开成 bq 调用。
      ;; 按符号名识别真正的 quasiquote 宏，跨实现一致地下钻模板。
      ((and (macro-function op) (string-equal (symbol-name op) "QUASIQUOTE"))
       (when (%arity ctx op args 1 1) (%walk-template (first args) ctx (1+ depth))))
      (t (%walk-op op args ctx depth place-p)))))

(defun %walk-args-tolerant (args ctx depth)
  "未知运算符（普通函数调用 / 未加载的宏）的实参可能是数据而非代码，
例如 (define-delimiter-table v (#\\Space #\\Tab ...)) 里的字符列表。
只下钻「看起来是形式」的元素：car 为符号或 lambda 形式的真列表；其余放行。
这样既不漏掉实参里真正的契约错（如 (my-fn (if 1 2 3 4))），也不把数据误判为调用。"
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
      ;; ---- 特殊形式（CL 标准 25 个，quote/function 在 %walk-list 处理）----
      (block (when (chk 1 nil) (%plain-sym ctx (first args) "block 名") (body 1)))
      (catch (when (chk 1 nil) (all)))
      (eval-when
        (when (chk 1 nil)
          (let ((sit (first args)))
            (cond ((not (%proper-list-p sit))
                   (%ferr ctx :binding "eval-when situation 列表必须是真列表：~S"
                          (%clip-form sit)))
                  (t (dolist (s sit)
                       (unless (member s '(:compile-toplevel :load-toplevel :execute
                                           compile load eval))
                         (%ferr ctx :shape "eval-when 非法 situation ~S" s))))))
          (body 1)))
      ((flet labels)
       (when (chk 1 nil) (%fn-bindings ctx (first args) :ordinary depth) (body 1)))
      (go (when (chk 1 1)
            (unless (or (symbolp (first args)) (integerp (first args)))
              (%ferr ctx :shape "go 标签必须是符号或整数：~S" (%clip-form (first args))))))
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
        (when (chk 1 2) (%plain-sym ctx (first args) "return-from 块名") (at 1)))
      (setq
        (let ((n (length args)))
          (cond ((oddp n) (%ferr ctx :arity "SETQ 需要偶数个参数，实际 ~D 个" n))
                (t (loop for tail on args by #'cddr do
                     (unless (symbolp (first tail))
                       (%ferr ctx :shape "SETQ 目标必须是符号，实际 ~S"
                              (%clip-form (first tail))))
                     (%walk (second tail) ctx (1+ depth)))))))
      (symbol-macrolet
        (when (chk 1 nil)
          (let ((bs (first args)))
            (cond ((not (%proper-list-p bs))
                   (%ferr ctx :binding "symbol-macrolet 绑定必须是真列表：~S"
                          (%clip-form bs)))
                  (t (let ((names nil))
                       (dolist (b bs)
                         (cond ((and (%proper-list-p b) (= (length b) 2))
                                (push (first b) names)
                                (%plain-sym ctx (first b) "symbol-macrolet 名")
                                (%walk (second b) ctx (1+ depth)))
                               (t (%ferr ctx :binding
                                         "symbol-macrolet 绑定必须是 (符号 展开式)：~S"
                                         (%clip-form b)))))
                       (%dup-check ctx names "symbol-macrolet 名")))))
          (body 1)))
      (tagbody (all))
      (the (when (chk 2 2) (at 1)))
      (throw (when (chk 2 2) (all)))
      (unwind-protect (when (chk 1 nil) (all)))
      ;; ---- 定义类 ----
      (defun
        (when (chk 2 nil)
          (%fname ctx (first args))
          (%ll ctx (second args) :ordinary)
          (body 2)))
      (defmacro
        (when (chk 2 nil)
          (%plain-sym ctx (first args) "宏名")
          (%ll ctx (second args) :macro)
          (body 2)))
      (lambda (when (chk 1 nil) (%ll ctx (first args) :ordinary) (body 1)))
      (deftype
        (when (chk 2 nil)
          (%plain-sym ctx (first args) "类型名")
          (%ll ctx (second args) :macro)
          (body 2)))
      (defgeneric
        (when (chk 2 nil) (%fname ctx (first args)) (%ll ctx (second args) :generic)))
      (defmethod
        (when (chk 2 nil)
          (%fname ctx (first args))
          ;; 名字之后可有若干限定符（:before/:after/:around），其后第一个列表是 lambda 列表
          (let ((tail (cdr args)) (ll nil) (rest nil))
            (loop while tail do
              (let ((e (car tail)))
                (cond ((and (null ll) (consp e)) (setf ll e rest (cdr tail)))
                      (t (pop tail)))))
            (cond ((null ll) (%ferr ctx :shape "defmethod 缺少 lambda 列表"))
                  (t (%ll ctx ll :generic) (%walk-body rest ctx depth))))))
      (define-modify-macro
        (when (chk 3 nil)
          (%plain-sym ctx (first args) "宏名")
          (%ll ctx (second args) :macro)))
      ((defparameter defvar defconstant)
        (when (chk 1 3)
          (%plain-sym ctx (first args) "变量名")
          (when (and (= (length args) 3) (not (stringp (third args))))
            (%ferr ctx :shape "~A 的第三个参数（文档串）必须是字符串：~S"
                   op (%clip-form (third args))))
          (at 1)))
      (define-symbol-macro
        (when (chk 2 2) (%plain-sym ctx (first args) "符号宏名") (at 1)))
      (define-condition
        (when (chk 2 nil)
          (%plain-sym ctx (first args) "条件名")
          (%clause-list ctx (second args) "define-condition 父类型列表" 0)
          (when (%proper-list-p (third args))
            (%clause-list ctx (third args) "define-condition 槽列表" 0))))
      (defclass
        (when (chk 3 nil)
          (%plain-sym ctx (first args) "类名")
          (%clause-list ctx (second args) "defclass 父类列表" 0)
          (%clause-list ctx (third args) "defclass 槽列表" 0)))
      (defstruct
        (when (chk 1 nil)
          (let ((nm (first args)))
            (unless (or (symbolp nm) (and (consp nm) (symbolp (first nm))))
              (%ferr ctx :shape "defstruct 名必须是符号或 (符号 . 选项)：~S"
                     (%clip-form nm))))))
      (defpackage
        (when (chk 1 nil)
          (unless (or (symbolp (first args)) (stringp (first args)))
            (%ferr ctx :shape "defpackage 名必须是符号或字符串：~S"
                   (%clip-form (first args))))))
      (in-package
        (when (chk 1 1)
          (unless (or (symbolp (first args)) (stringp (first args)))
            (%ferr ctx :shape "in-package 名必须是符号或字符串：~S"
                   (%clip-form (first args))))))
      ;; ---- 条件 / 迭代 ----
      ((when unless) (when (chk 1 nil) (all)))
      (cond
        (%clause-list ctx args "cond 子句" 1)
        (dolist (c args)
          (when (%proper-list-p c) (%walk-body c ctx depth))))
      ((case ecase typecase etypecase)
        (when (chk 1 nil)
          (%clause-list ctx (rest args) "case 子句" 1)
          (at 0)
          (dolist (c (rest args))
            (when (%proper-list-p c) (%walk-body (rest c) ctx depth)))))
      ((ccase ctypecase)
        (when (chk 1 nil)
          (%clause-list ctx (rest args) "case 子句" 1)
          (place 0)
          (dolist (c (rest args))
            (when (%proper-list-p c) (%walk-body (rest c) ctx depth)))))
      ((dolist dotimes)
        (when (chk 1 nil)
          (let ((b (first args)))
            (cond ((not (%proper-list-p b))
                   (%ferr ctx :binding "~A 绑定必须是真列表：~S" op (%clip-form b)))
                  ((not (<= 2 (length b) 3))
                   (%ferr ctx :binding "~A 绑定必须是 (变量 序列/次数 [结果])：~S"
                          op (%clip-form b)))
                  (t (%plain-sym ctx (first b) (format nil "~A 变量" op))
                     (%walk (second b) ctx (1+ depth))
                     (%walk (third b) ctx (1+ depth)))))
          (body 1)))
      ((do do*)
        (when (chk 2 nil)
          (%do-bindings ctx (first args) depth (eq op 'do))
          (let ((end (second args)))
            (cond ((not (%proper-list-p end))
                   (%ferr ctx :binding "do 结束测试必须是真列表：~S" (%clip-form end)))
                  ((null end) (%ferr ctx :binding "do 结束测试不能为空"))
                  (t (%walk-body end ctx depth))))
          (body 2)))
      (loop nil) ; loop 有自己的语法，本层不下钻（宁漏不假）
      ;; ---- 多值 ----
      (multiple-value-bind
        (when (chk 2 nil)
          (%var-list ctx (first args) "multiple-value-bind 变量列表")
          (at 1) (body 2)))
      (multiple-value-setq
        (when (chk 2 2)
          (%var-list ctx (first args) "multiple-value-setq 变量列表")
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
      ;; ---- 赋值 / 修改宏 ----
      ((setf psetf)
        (let ((n (length args)))
          (cond ((or (zerop n) (oddp n))
                 (%ferr ctx :arity "~A 需要偶数个（≥2）参数，实际 ~D 个" op n))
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
            (%ferr ctx :binding "assert 的 place 列表必须是真列表：~S"
                   (%clip-form (second args))))
          (when (%proper-list-p (second args))
            (dolist (p (second args)) (%place-safe p ctx depth)))
          (%walk-body (nthcdr 2 args) ctx depth)))
      (check-type
        (when (chk 2 3)
          (place 0)
          (when (and (= (length args) 3) (not (stringp (third args))))
            (%ferr ctx :shape "check-type 的第三个参数（说明串）必须是字符串：~S"
                   (%clip-form (third args))))))
      ;; ---- with-* 家族 ----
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
          ;; (var) 或 (var 串 {关键字 值}*)：长度 1，或长度 ≥2 且 (长度-2) 为偶数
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
          (%clause-list ctx (first args) (format nil "~A 槽列表" op) 0)
          (at 1) (body 2)))
      (with-standard-io-syntax (all))
      (with-condition-restarts (when (chk 2 nil) (all)))
      ;; ---- 条件系统 ----
      (handler-case
        (when (chk 1 nil)
          (at 0)
          (%clause-list ctx (rest args) "handler-case 子句" 1)
          (dolist (c (rest args))
            (when (%proper-list-p c)
              (let ((ll (second c)))
                (unless (or (null ll) (and (%proper-list-p ll) (<= (length ll) 1)))
                  (%ferr ctx :binding "handler-case 子句的变量列表至多一个变量：~S"
                         (%clip-form ll))))
              (%walk-body (cddr c) ctx depth)))))
      (handler-bind
        (when (chk 1 nil)
          (at 0)
          (%clause-list ctx (rest args) "handler-bind 子句" 2)
          (dolist (c (rest args))
            (when (%proper-list-p c) (%walk (second c) ctx (1+ depth))))))
      (restart-case
        (when (chk 1 nil)
          (at 0)
          (%clause-list ctx (rest args) "restart-case 子句" 1)
          (dolist (c (rest args))
            (when (%proper-list-p c)
              (%plain-sym ctx (first c) "restart 名")
              (unless (%proper-list-p (second c))
                (%ferr ctx :binding "restart-case 子句的变量列表必须是真列表：~S"
                       (%clip-form (second c))))
              ;; 变量列表之后是 :interactive/:report/:test 关键字+值与体，
              ;; 关键字是原子自然跳过，值（lambda/字符串）按形式走。
              (%walk-body (cddr c) ctx depth)))))
      (ignore-errors (all))
      ;; ---- format ----
      (format
        (when (chk 2 nil)
          (at 0)
          (when (stringp (second args)) (%format-control ctx (second args)))
          (%walk-body (nthcdr 2 args) ctx depth)))
      ;; ---- 声明标记 / 未知 ----
      ((declare proclaim declaim) nil)
      (otherwise
       (cond ((or (macro-function op) (special-operator-p op)) nil)
             ((%fctx-descend ctx) (%walk-args-tolerant args ctx depth))
             (t nil))))))

;;; ---- 读入顶层形式（沙箱 + 失败重同步）----

(defparameter *forms-scratch-seq* 0)

(defun %skip-trivia (text i n)
  "跳过空白 / 行注释 / 嵌套块注释，返回下一个实质字符偏移。"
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
  "在括号事件表里找 open-idx 处开括号的匹配闭括号偏移；找不到返回 NIL。"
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
  "用宿主 reader 逐个读入顶层形式并走契约。返回跳过的形式数。
读入失败时用第一层的括号事件精确重同步到本形式之后，继续检查后续形式，
因此本层也能给出完整错误列表（宿主 reader 本身停在第一个错误）。
含 #. 的形式因 *read-eval* NIL 被拒：跳过而非报错（不执行被检文本）。"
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
                         (t (%ferr ctx :read "宿主 reader 读入失败：~A"
                                   (%clip-msg msg))))
                       (file-position s resume)))
                    ((eq form eof) (return))
                    (t (%walk form ctx 0)))))))
          skipped)
      (ignore-errors (delete-package pkg)))))

;;; ---- 对外接口 ----

(defun scan-forms (text &key (descend-unknown t))
  "第三层（opt-in）：形式语法契约检查。返回 (values errors skipped)。
errors = ((kind index detail) ...)，index 为出错顶层形式的 0 基起始偏移，
detail 为中文说明；kind ∈ :read :arity :lambda-list :binding :shape。
skipped = 因 #. 读时求值被沙箱拒绝而跳过的顶层形式数。无错时 errors=NIL。

检查内容：特殊形式与标准宏的参数个数、lambda 列表合法性（形状/关键字顺序/
重名/不可绑定符号）、let/flet/do/prog 等绑定形状、case/cond/handler-case 子句形状、
defun/defclass/defpackage 等名字形状、setq/setf 目标与配对、format 控制串指令
白名单与配对平衡。

与前两层的关系：完全独立，不改 scan / scan-syntax / fix-text 的任何语义。
本层用宿主 reader 读入形式，故依赖环境态（包是否存在、宏是否已加载、*readtable*），
这是它与零环境态的第二层的本质区别，也是它必须 opt-in 的原因。
安全措施：*read-eval* 绑 NIL（绝不执行被检文本里的 #.），读入用一次性 scratch 包
（不污染用户当前包）；不做 macroexpand（避免吞错与 lambda 无限再展开）；
已加载的宏与未知特殊形式不下钻，普通函数调用的实参只下钻「形如调用」的元素
（car 是符号或 lambda 形式的列表），字符列表等数据实参一律放行；
深度上限 200、节点预算 200000。
已知边界：loop 不下钻；#+/#- 只查被选中分支；defclass/defstruct/defpackage 的
选项列表不下钻；反引号模板在 SBCL 下钻、在 LW 读时已展开。
调用方应先用 scan / scan-syntax 确认前两层干净——不平衡文本读入必然失败。"
  (let ((ctx (make-%fctx :descend descend-unknown)))
    (let ((skipped (%read-top-forms text ctx)))
      (values (nreverse (%fctx-errors ctx)) skipped))))