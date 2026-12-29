;;;; demo.lisp — cl-paren-fix 使用示例。
;;;; 加载库后运行: (cl-paren-fix-demo:run)
;;;; 无顶层调用/quit，加载只定义函数零副作用（热重载安全）。
(defpackage #:cl-paren-fix-demo
  (:use #:cl)
  (:import-from #:cl-paren-fix #:scan #:balanced-p #:fix-text #:fix-file)
  (:export #:run))
(in-package #:cl-paren-fix-demo)

;;; ---- 参数（置顶赋值，run 时打印）----
(defparameter *missing-closer*
  "(defun area (r)
  (* pi r r)
")
(defparameter *extra-closer*
  "(defun area (r)
  (* pi r r))
)
")
(defparameter *balanced*
  "(defun area (r)
  (* pi r r))
")
(defparameter *lexical*
  "(defun demo ()
  (format t \"~A\" '(#\\( #\\)))
  #| (ignored paren |#
  (list 1 2 3))
")
(defparameter *temp-file* "D:/qoder_tmp_code/cl-paren-fix-demo-sample.lisp")

(defun %show (label input)
  "演示 fix-text：打印输入、是否平衡、修复结果与编辑说明。"
  (format t "~&--- ~A ---~%" label)
  (format t "~&输入:~%~A~%" input)
  (format t "~&平衡? ~A  错误: ~S~%" (balanced-p input) (scan input))
  (multiple-value-bind (fixed changes) (fix-text input)
    (format t "~&修复后:~%~A~%" fixed)
    (format t "~&修复后平衡? ~A~%" (balanced-p fixed))
    (format t "~&编辑说明: ~S~%~%" changes)))

(defun run ()
  "运行全部示例。"
  (format t "~&=== cl-paren-fix 使用示例 ===~%")
  (format t "~&参数: *temp-file* = ~A~%~%" *temp-file*)
  (%show "1. 缺尾闭括号（自动补闭）" *missing-closer*)
  (%show "2. 多余闭括号（自动删除）" *extra-closer*)
  (%show "3. 已平衡（原样返回）" *balanced*)
  (%show "4. 字符串/字符字面量/块注释内括号忽略" *lexical*)
  ;; fix-file 演示：写一个缺尾闭的临时文件，dry-run 预览再实修
  (format t "~&--- 5. fix-file（先 dry-run 预览，再实修）---~%")
  (with-open-file (s *temp-file* :direction :output :if-exists :supersede
                                 :external-format :utf-8)
    (write-string *missing-closer* s))
  (format t "~&已写临时文件 ~A（缺尾闭）~%" *temp-file*)
  (multiple-value-bind (changed changes) (fix-file *temp-file* :dry-run t)
    (format t "~&dry-run: changed=~A changes=~S（未写盘）~%" changed changes))
  (multiple-value-bind (changed changes) (fix-file *temp-file*)
    (format t "~&实修: changed=~A changes=~S~%" changed changes))
  (format t "~&实修后文件平衡? ~A~%"
          (balanced-p (with-open-file (s *temp-file* :external-format :utf-8)
                        (let ((seq (make-string (file-length s))))
                          (read-sequence seq s) seq))))
  (format t "~&=== 示例结束 ===~%"))