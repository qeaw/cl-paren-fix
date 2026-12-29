;;;; package.lisp — cl-paren-fix 公共 API。
(defpackage #:cl-paren-fix
  (:use #:cl)
  (:export #:scan
           #:balanced-p
           #:fix-text
           #:fix-file))