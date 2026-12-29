;;;; tests.lisp — cl-paren-fix 回归测试。运行: (cl-paren-fix-test:run-tests) → 失败数。
;;;; 或经 ASDF: (asdf:test-system :cl-paren-fix)。无顶层 quit（热重载安全）。
(defpackage #:cl-paren-fix-test
  (:use #:cl)
  (:import-from #:cl-paren-fix #:scan #:balanced-p #:fix-text)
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
      (ignore-errors (delete-file tmp)))))

(defun run-tests ()
  "运行全部测试，返回失败数（0=全过）。"
  (setf *pass* 0 *fail* 0)
  (format t "~&=== cl-paren-fix 回归测试 ===~%")
  (%synthetic)
  (%corpus)
  (%check-hook)
  (format t "~&~%=== 汇总: ~D PASS / ~D FAIL ===~%" *pass* *fail*)
  (format t "~&~A~%" (if (zerop *fail*) "CL-PAREN-FIX-TEST-OK" "CL-PAREN-FIX-TEST-FAILED"))
  *fail*)