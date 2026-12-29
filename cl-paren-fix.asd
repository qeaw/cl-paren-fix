;;;; cl-paren-fix.asd — CL 原生 parinfer 式括号修复库（quicklisp 兼容，零外部依赖）。
(defsystem "cl-paren-fix"
  :description "CL-native parinfer-style indent-mode parenthesis repair for Common Lisp source text."
  :long-description "A self-contained Common Lisp library that detects and minimally repairs unbalanced parentheses in CL source, using a CL-aware lexical state machine (strings, line comments, nested #| |# block comments, #\\ character literals, |bar| symbols, single escape). Repair is indent-aware but conservative: it only auto-closes at top-level form boundaries, deletes unmatched closers, and balances remaining openers at EOF. Balanced input is returned unchanged; string/block/bar errors are refused."
  :version "0.2.0"
  :depends-on ()
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "scan")
                             (:file "fix")
                             (:file "check"))))
  :in-order-to ((test-op (test-op "cl-paren-fix/test"))))

(defsystem "cl-paren-fix/test"
  :description "Tests for cl-paren-fix."
  :depends-on ("cl-paren-fix")
  :components ((:module "test"
                :components ((:file "tests"))))
  :perform (test-op (o c)
             (unless (zerop (uiop:symbol-call "CL-PAREN-FIX-TEST" "RUN-TESTS"))
               (error "cl-paren-fix tests failed"))))