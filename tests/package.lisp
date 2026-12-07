;;;; tests/package.lisp

(defpackage #:tree-sitter/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:ts #:tree-sitter))
  (:export #:run-tests #:tree-sitter))
