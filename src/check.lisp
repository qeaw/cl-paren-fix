;;;; check.lisp — 括弧检查器 + 编辑器钩子 + 检查失败自动修复层（库内单一实现）。
;;;; CLI:  (cl-paren-fix:main) 配合 --script 参数 FILE.lisp|DIR ... 或 --hook。
;;;; Hook: stdin 收 Qoder PostToolUse JSON；失败 exit 2 + stderr 反馈（含 AUTOFIXED diff）。
;;;; 复用 scan.lisp 的 %scan 与 fix.lisp 的 fix-text / 精确 %read-text，无外部依赖。
(in-package #:cl-paren-fix)

(defparameter *lisp-exts* '("lisp" "asd" "lsp" "cl"))

(defun %line-starts (text)
  (let ((starts (list 0)))
    (loop for i from 0 below (length text)
          when (char= (schar text i) #\Newline) do (push (1+ i) starts))
    (coerce (nreverse starts) 'vector)))

(defun %line-col (starts idx)
  (let ((lo 0) (hi (1- (length starts))))
    (loop while (< lo hi) do
      (let ((mid (ash (+ lo hi 1) -1)))
        (if (<= (aref starts mid) idx) (setf lo mid) (setf hi (1- mid)))))
    (values (1+ lo) (1+ (- idx (aref starts lo))))))

(defun %snippet (text starts ln)
  (let* ((from (aref starts (1- ln)))
         (to (if (< ln (length starts)) (1- (aref starts ln)) (length text)))
         (line (string-trim '(#\Space #\Tab #\Return) (subseq text from to))))
    (if (> (length line) 100) (concatenate 'string (subseq line 0 100) "...") line)))

(defun %kind-zh (kind)
  (ecase kind
    (:extra "多余的 ')'")
    (:unclosed "未闭合的 '('（到文件末尾仍未关闭，最内层在前）")
    (:string "字符串未闭合（缺少收尾双引号）")
    (:block "块注释 #| 未闭合（缺少 |#）")
    (:bar "竖线符号 | 未闭合")
    (:dot "点上下文非法（孤立点 / 一层多点 / 点前无元素 / 点后无元素或多于一个元素）")
    (:label "#n# 引用了未定义的 #n= 标签（标签作用域限于同一顶层形式）")
    (:read "宿主 reader 读入失败（包不存在 / 读宏缺失 / 数字语法错等）")
    (:arity "参数个数不符合该运算符的契约")
    (:lambda-list "lambda 列表非法（参数形状 / 关键字顺序 / 重名 / 不可绑定符号）")
    (:binding "绑定列表或子句形状非法")
    (:shape "形式结构非法")))

(defun format-errors (path text errors &optional (header "LISP-PAREN-FAIL"))
  "把扫描错误格式化为多行反馈文本（含行:列与代码片段）。header 可指定首行标记。
前两层错误是 (kind . index)；第三层（scan-forms）是 (kind index detail)，
多出的 detail 另起一行输出。两种形状可混在同一列表里。"
  (let ((starts (%line-starts text)))
    (with-output-to-string (o)
      (format o "~a ~a~%" header path)
      (dolist (e errors)
        (let ((idx (if (consp (cdr e)) (second e) (cdr e)))
              (detail (and (consp (cdr e)) (third e))))
          (multiple-value-bind (ln col) (%line-col starts idx)
            (format o "  ~a @ ~d:~d  | ~a~%"
                    (%kind-zh (car e)) ln col (%snippet text starts ln))
            (when detail (format o "      → ~a~%" detail))))))))

(defun %read-normalized (path)
  (with-open-file (s path :direction :input :external-format :utf-8)
    (with-output-to-string (o)
      (loop for line = (read-line s nil nil) while line do (write-line line o)))))

(defun %write-exact (path text)
  (with-open-file (s path :direction :output :external-format :utf-8
                        :if-exists :supersede :if-does-not-exist :create)
    (write-string text s)))

(defun %split-lines (text)
  (let ((lines nil) (start 0))
    (loop for i from 0 below (length text) do
      (when (char= (schar text i) #\Newline)
        (push (string-trim '(#\Return) (subseq text start i)) lines)
        (setf start (1+ i))))
    (when (< start (length text))
      (push (string-trim '(#\Return) (subseq text start)) lines))
    (nreverse lines)))

(defun %clip (s)
  (if (> (length s) 120) (concatenate 'string (subseq s 0 120) "...") s))

(defun %diff-lines (orig fixed)
  "括号增删不改变行结构，逐行对齐输出 -/+ diff。"
  (let ((a (%split-lines orig)) (b (%split-lines fixed))
        (o (make-string-output-stream)))
    (when (/= (length a) (length b))
      (format o "  (行数变化，请整文件审查)~%"))
    (loop for x in a for y in b for n from 1 do
      (unless (string= x y)
        (format o "  @line ~d:~%    - ~a~%    + ~a~%" n (%clip x) (%clip y))))
    (get-output-stream-string o)))

(defun lisp-file-p (path)
  "路径后缀是否属 Lisp 源文件（lisp/asd/lsp/cl）。"
  (member (string-downcase (or (pathname-type path) "")) *lisp-exts* :test #'string=))

(defun %dir-p (a)
  (let ((tru (probe-file a)))
    (and tru (null (pathname-name tru)) (null (pathname-type tru)))))

(defun %dir-lisp-files (dir)
  (loop for ext in *lisp-exts*
        append (directory (merge-pathnames (concatenate 'string "*." ext) dir))))

(defun %subdirs (dir)
  (directory (merge-pathnames "*/" dir)))

(defun %collect (args)
  (let ((paths nil))
    (dolist (a args)
      (if (%dir-p a)
          (labels ((walk (d)
                     (dolist (f (%dir-lisp-files d)) (push (namestring f) paths))
                     (dolist (sub (%subdirs d)) (walk sub))))
            (walk (probe-file a)))
          (push a paths)))
    (nreverse paths)))

(defun check-file (path &key forms)
  "读文件（行规范化）扫描，返回 (values errors text)。
errors 含两层：括号/字符串/注释闭合（%scan）+ 读语法（%scan-syntax）。
:forms t 额外追加第三层形式语法契约错误（opt-in，默认关闭）；仅在前两层
干净时才读入形式——不平衡文本读入必然失败，追加只会产生噪声。"
  (let ((text (%read-normalized path)))
    (let ((errors (append (%scan text) (%scan-syntax text))))
      (values (if (and forms (null errors))
                  (append errors (scan-forms text))
                  errors)
              text))))

(defun check-and-fix (path &key forms)
  "返回 (values status body)。status: :ok / :fixed / :fail；body 为反馈文本（:ok 时 NIL）。
检查失败且仅括号错误时调 fix-text 自动修复写盘→复查；复查通过回 :fixed + diff 供审查；
拒修/修复失败/复查失败均保留或还原原文回 :fail。
读语法错（:dot/:label）与字符串/块注释同策略：只报告、不自动修复，一律 :fail。
:forms t 时（opt-in，默认关闭）前两层干净后再走第三层形式语法契约；
第三层错误同样只报告不修复，回 :fail + LISP-FORM-FAIL。默认路径与旧版逐字节一致。"
  (let* ((orig (%read-text path))
         (errors (%scan orig))
         (syntax (%scan-syntax orig)))
    (cond
      ((and (null errors) (null syntax))
       (let ((form-errs (and forms (scan-forms orig))))
         (if form-errs
             (values :fail
                     (concatenate 'string
                                  (format-errors path orig form-errs "LISP-FORM-FAIL")
                                  "形式语法契约错误不自动修复（意图无法安全推断），请手动修正后重试。"
                                  '(#\Newline)))
             (values :ok nil))))
      (syntax
       (values :fail
               (concatenate 'string
                            (format-errors path orig syntax "LISP-SYNTAX-FAIL")
                            (if errors (format-errors path orig errors) "")
                            "读语法错误不自动修复（无法安全推断意图），请手动修正后重试。"
                            '(#\Newline))))
      (t
       (let ((base (concatenate 'string (format-errors path orig errors)
                                "请修复括弧/字符串/注释闭合后重试。" '(#\Newline))))
         (multiple-value-bind (fixed changes) (fix-text orig)
           (cond
             ((or (null changes)
                  (some (lambda (c) (or (search "SKIP" c) (search "FAIL" c))) changes))
              (values :fail (concatenate 'string base
                                         "（自动修复拒修/失败，保留原文。）" '(#\Newline))))
             ((%scan fixed)
              (values :fail (concatenate 'string base
                                         "（自动修复后仍不平衡，保留原文。）" '(#\Newline))))
             (t
              (%write-exact path fixed)
              (if (%scan (%read-text path))
                  (progn (%write-exact path orig)
                         (values :fail (concatenate 'string base
                                                    "（写盘复查失败，已还原原文。）" '(#\Newline))))
                  (values :fixed
                          (with-output-to-string (o)
                            (format o "LISP-PAREN-AUTOFIXED ~a~%" path)
                            (format o "  检查失败→cl-paren-fix 自动修复已写盘→复查通过（括弧已平衡）。~%")
                            (format o "  编辑: ~{~a~^; ~}~%" changes)
                            (format o "  diff（仅括号增删）:~%")
                            (write-string (%diff-lines orig fixed) o)
                            (format o "  请审查 diff 的语义意图；中段缺闭括号只保证平衡，结构不符预期请手动调整。~%"))))))))))))

(defun json-string (json key)
  "从 JSON 文本里抽取 \"key\" 对应的字符串值（仅处理单字段，含基本转义）。"
  (let ((pat (concatenate 'string "\"" key "\"")))
    (let ((k (search pat json)))
      (when k
        (let ((i (+ k (length pat))))
          (loop while (and (< i (length json)) (member (schar json i) '(#\Space #\Tab #\Newline #\Return))) do (incf i))
          (when (and (< i (length json)) (char= (schar json i) #\:))
            (incf i)
            (loop while (and (< i (length json)) (member (schar json i) '(#\Space #\Tab #\Newline #\Return))) do (incf i))
            (when (and (< i (length json)) (char= (schar json i) #\"))
              (incf i)
              (with-output-to-string (o)
                (loop while (< i (length json)) do
                  (let ((c (schar json i)))
                    (cond
                      ((char= c #\\)
                       (incf i)
                       (when (< i (length json))
                         (let ((e (schar json i)))
                           (case e
                             (#\" (write-char #\" o)) (#\\ (write-char #\\ o))
                             (#\/ (write-char #\/ o)) (#\b (write-char #\Backspace o))
                             (#\f (write-char #\Page o)) (#\n (write-char #\Newline o))
                             (#\r (write-char #\Return o)) (#\t (write-char #\Tab o))
                             (#\u (when (<= (+ i 4) (length json))
                                    (let ((hex (subseq json (1+ i) (+ i 5))))
                                      (write-char (code-char (parse-integer hex :radix 16)) o)
                                      (incf i 4))))
                             (t (write-char e o))))
                         (incf i)))
                      ((char= c #\") (return))
                      (t (write-char c o) (incf i)))))))))))))

(defun %stdin-string ()
  (with-output-to-string (o)
    (loop for l = (read-line *standard-input* nil nil) while l do (write-line l o))))

(defun %exit (code)
  (finish-output)
  #+sbcl (sb-ext:exit :code code)
  #+lispworks (lw:quit)
  #-(or sbcl lispworks) (quit))

(defun %hook ()
  (handler-case
      (let* ((json (%stdin-string))
             (path (or (json-string json "file_path") (json-string json "filePath"))))
        (when (and path (lisp-file-p path))
          (multiple-value-bind (status body) (check-and-fix path)
            (unless (eq status :ok)
              (write-string body *error-output*)
              (%exit 2))))
        (%exit 0))
    (error () (%exit 0))))

(defun %cli (args)
  (let* ((forms (and (member "--forms" args :test #'string=) t))
         (paths (%collect (remove "--forms" args :test #'string=))))
    (when (null paths)
      (format t "usage: cl-paren-fix [--hook] [--forms] FILE.lisp|DIR ...~%")
      (%exit 1))
    (let ((failed 0) (checked 0))
      (dolist (p paths)
        (handler-case
            (multiple-value-bind (errors text) (check-file p :forms forms)
              (incf checked)
              (cond (errors
                     (incf failed)
                     ;; 第三层错误是三元列表 (kind index detail)，前两层是点对。
                     ;; check-file 只在前两层干净时追加第三层，故不会混形。
                     (write-string
                      (format-errors p text errors
                                     (if (consp (cdr (first errors)))
                                         "LISP-FORM-FAIL"
                                         "LISP-PAREN-FAIL"))))
                    (t (format t "OK ~a~%" p))))
          (error (e) (format t "SKIP ~a: ~a~%" p e))))
      (format t "== ~d files checked, ~d failed~a ==~%" checked failed
              (if forms " (含第三层形式契约)" ""))
      (%exit (if (zerop failed) 0 1)))))

(defun %user-args ()
  #+sbcl (cdr sb-ext:*posix-argv*)
  #+lispworks (cdr system:*line-arguments-list*)
  #-(or sbcl lispworks) nil)

(defun main ()
  "CLI/钩子入口：--hook 走钩子，否则检查 FILE/DIR 参数。"
  (let ((args (%user-args)))
    (if (member "--hook" args :test #'string=)
        (%hook)
        (%cli args))))