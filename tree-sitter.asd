;;;; tree-sitter.asd

(defsystem "tree-sitter"
  :description "Common Lisp bindings for the tree-sitter incremental parsing library."
  :version "0.1.0"
  :license "MIT"
  :depends-on ("cffi" "cffi-libffi" "babel" "trivial-garbage" "bordeaux-threads" "cl-ppcre")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "ffi")
               (:file "conditions")
               (:file "language")
               (:file "lookahead")
               (:file "tree")
               (:file "node")
               (:file "offsets")
               (:file "parser")
               (:file "cursor")
               (:file "query")
               (:file "directives")
               (:file "locals")
               (:file "highlight")
               (:file "tags")
               (:file "folds")
               (:file "indent")
               (:file "textobjects")
               (:file "injections"))
  :in-order-to ((test-op (test-op "tree-sitter/tests"))))

(defsystem "tree-sitter/tests"
  :description "FiveAM test suite for the tree-sitter bindings."
  :depends-on ("tree-sitter" "tree-sitter/cli" "fiveam" "bordeaux-threads"
               "trivial-garbage" "babel")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "tests"))
  :perform (test-op (o c)
             (unless (symbol-call :tree-sitter/tests :run-tests)
               (error "tree-sitter tests failed"))))

(defsystem "tree-sitter/cli"
  :description "Command line driver for the tree-sitter bindings."
  :depends-on ("tree-sitter" "babel")
  :pathname "cli/"
  :components ((:file "main"))
  :build-operation "program-op"
  :build-pathname "../bin/cl-tree-sitter"
  :entry-point "tree-sitter/cli:main")
