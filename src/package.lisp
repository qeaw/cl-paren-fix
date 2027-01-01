;;;; package.lisp — cl-paren-fix public API.
(defpackage #:cl-paren-fix
  (:use #:cl)
  (:export #:scan
           #:scan-syntax
           #:scan-forms
           #:balanced-p
           #:fix-text
           #:fix-file
           #:check-file
           #:format-errors
           #:check-and-fix
           #:lisp-file-p
           #:json-string
           #:main))