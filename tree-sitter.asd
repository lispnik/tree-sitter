;;;; tree-sitter.asd

(defsystem "tree-sitter"
  :description "Common Lisp bindings for the tree-sitter incremental parsing library."
  :version "0.1.0"
  :license "MIT"
  :depends-on ("cffi" "cffi-libffi" "babel" "trivial-garbage" "cl-ppcre")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "ffi")
               (:file "conditions")
               (:file "language")
               (:file "lookahead")
               (:file "tree")
               (:file "node")
               (:file "parser")
               (:file "cursor")
               (:file "query")
               (:file "locals")
               (:file "highlight"))
  :in-order-to ((test-op (test-op "tree-sitter/tests"))))

(defsystem "tree-sitter/tests"
  :description "FiveAM test suite for the tree-sitter bindings."
  :depends-on ("tree-sitter" "fiveam")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "tests"))
  :perform (test-op (o c)
             (unless (symbol-call :tree-sitter/tests :run-tests)
               (error "tree-sitter tests failed"))))

(defsystem "tree-sitter/cli"
  :description "Command line driver for the tree-sitter bindings."
  :depends-on ("tree-sitter")
  :pathname "cli/"
  :components ((:file "main"))
  :build-operation "program-op"
  :build-pathname "../bin/cl-tree-sitter"
  :entry-point "tree-sitter/cli:main")
