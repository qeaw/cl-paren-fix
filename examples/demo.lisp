;;;; demo.lisp — cl-paren-fix usage examples.
;;;; After loading the library, run: (cl-paren-fix-demo:run)
;;;; No top-level calls/quit; loading only defines functions, zero side effects (hot-reload safe).
(defpackage #:cl-paren-fix-demo
  (:use #:cl)
  (:import-from #:cl-paren-fix #:scan #:balanced-p #:fix-text #:fix-file)
  (:export #:run))
(in-package #:cl-paren-fix-demo)

;;; ---- Parameters (assigned at top, printed by run) ----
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
  "Demonstrate fix-text: print the input, balance status, repair result, and edit description."
  (format t "~&--- ~A ---~%" label)
  (format t "~&Input:~%~A~%" input)
  (format t "~&Balanced? ~A  Errors: ~S~%" (balanced-p input) (scan input))
  (multiple-value-bind (fixed changes) (fix-text input)
    (format t "~&After repair:~%~A~%" fixed)
    (format t "~&Balanced after repair? ~A~%" (balanced-p fixed))
    (format t "~&Edit description: ~S~%~%" changes)))

(defun run ()
  "Run all examples."
  (format t "~&=== cl-paren-fix usage examples ===~%")
  (format t "~&Parameter: *temp-file* = ~A~%~%" *temp-file*)
  (%show "1. Missing trailing closer (auto-close)" *missing-closer*)
  (%show "2. Extra closer (auto-delete)" *extra-closer*)
  (%show "3. Already balanced (returned unchanged)" *balanced*)
  (%show "4. Parens inside strings/character literals/block comments ignored" *lexical*)
  ;; fix-file demo: write a temp file missing a trailing closer, dry-run preview then actual repair
  (format t "~&--- 5. fix-file (dry-run preview first, then actual repair) ---~%")
  (with-open-file (s *temp-file* :direction :output :if-exists :supersede
                                 :external-format :utf-8)
    (write-string *missing-closer* s))
  (format t "~&Wrote temp file ~A (missing trailing closer)~%" *temp-file*)
  (multiple-value-bind (changed changes) (fix-file *temp-file* :dry-run t)
    (format t "~&dry-run: changed=~A changes=~S (not written to disk)~%" changed changes))
  (multiple-value-bind (changed changes) (fix-file *temp-file*)
    (format t "~&Actual repair: changed=~A changes=~S~%" changed changes))
  (format t "~&File balanced after repair? ~A~%"
          (balanced-p (with-open-file (s *temp-file* :external-format :utf-8)
                        (let ((seq (make-string (file-length s))))
                          (read-sequence seq s) seq))))
  (format t "~&=== End of examples ===~%"))