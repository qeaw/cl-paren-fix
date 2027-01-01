;;;; cl-paren-fix.asd — CL-native parinfer-style paren-repair library (quicklisp compatible, zero external dependencies).
(defsystem "cl-paren-fix"
  :description "CL-native parinfer-style indent-mode parenthesis repair for Common Lisp source text."
  :long-description "A self-contained Common Lisp library that detects and minimally repairs unbalanced parentheses in CL source, using a CL-aware lexical state machine (strings, line comments, nested #| |# block comments, #\\ character literals, |bar| symbols, single escape). Repair is indent-aware but conservative: it deletes unmatched closers, auto-closes at top-level form boundaries and at dedent boundaries (a structural line whose indent is <= the column of an unclosed opener, so a closer missing inside a mid-file form lands at the defect instead of at EOF), and balances remaining openers at EOF. The dedent candidate is only accepted when it neither deletes more existing closers nor creates more orphan indented forms than the plain top-level candidate, so legitimately aligned continuation lines (e.g. let* bindings aligned with the binding-list paren) are not mistaken for boundaries. Balanced input is returned unchanged; string/block/bar errors are refused. Since v0.4.0 a separate deterministic read-syntax layer (scan-syntax) reports dot-context errors and undefined #n# label references without touching the reader, *readtable*, *package* or *features*; those errors are reported for review and never auto-repaired, and the paren repair path is unchanged. Since v0.4.1 the lexical hot path replaces two per-character member searches with a macro-generated 128-entry char-code delimiter table and uses character-keyed case dispatch in both scanners; results are byte-identical to v0.4.0 across a 92-text baseline and measured faster on both SBCL and LispWorks. Since v0.5.0 an opt-in third layer (scan-forms) checks form-syntax contracts — special-operator and standard-macro argument counts, lambda-list legality, binding and clause shapes, definition name shapes, setq/setf targets and format control strings — by reading forms with the host reader under a sandbox (*read-eval* nil, a throwaway scratch package) and walking the ORIGINAL forms without macroexpansion. It is fully decoupled from the first two layers: scan, scan-syntax and fix-text semantics are unchanged, check-file/check-and-fix only consult it when given :forms t (CLI --forms), and its errors are reported for review and never auto-repaired."
  :version "0.5.1"
  :depends-on ()
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "delims")
                             (:file "scan")
                             (:file "syntax")
                             (:file "fix")
                             (:file "forms")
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