;;;; tests/tests.lisp
;;;;
;;;; The suite needs the Python grammar (libtree-sitter-python).  Tests are
;;;; skipped, not failed, when it is not installed.

(in-package #:tree-sitter/tests)

(def-suite tree-sitter
  :description "Tests for the tree-sitter bindings.")

(in-suite tree-sitter)

(defun run-tests ()
  "Run the whole suite.  Returns true if every test passed."
  (run! 'tree-sitter))

(defvar *python*
  (handler-case (ts:load-language "python")
    (ts:language-not-found () nil)))

(defmacro python-test (name &body body)
  "Define a test that is skipped when the Python grammar is unavailable."
  `(test ,name
     (if *python*
         (progn ,@body)
         (skip "The Python grammar (libtree-sitter-python) is not installed."))))

(defparameter *source*
  (format nil "def add(a, b):~%    return a + b~%~%total = add(1, 2)  # sum~%"))

(defun parse (&optional (source *source*))
  (ts:parse-string *python* source))

(defun root (&optional (source *source*))
  (ts:tree-root-node (parse source)))

(defun find-node (root type)
  "The first node of TYPE under ROOT, in document order."
  (ts:do-tree (node root)
    (when (string= type (ts:node-type node))
      (return node))))

(defun point= (point row column)
  (and (= row (ts:point-row point)) (= column (ts:point-column point))))

;;; ---------------------------------------------------------------------------
;;; Languages

(python-test language-metadata
  (is (string= "python" (ts:language-name *python*)))
  (is (<= ts:+min-compatible-language-version+
          (ts:language-abi-version *python*)
          ts:+language-version+))
  (is (plusp (ts:language-symbol-count *python*)))
  (is (plusp (ts:language-state-count *python*)))
  (is (plusp (ts:language-field-count *python*)))
  (let ((version (ts:language-version *python*)))
    (is (or (null version)
            (and (= 3 (length version)) (every #'integerp version))))))

(python-test language-is-cached
  (is (eq *python* (ts:load-language :python)))
  (is (eq *python* (ts:load-language "PYTHON")))
  (is (eq *python* (ts:ensure-language *python*)))
  (is (member "python" (ts:available-languages) :test #'string=)))

(python-test language-symbols-and-fields
  (let ((id (ts:language-symbol-id *python* "function_definition")))
    (is (integerp id))
    (is (string= "function_definition" (ts:language-symbol-name *python* id)))
    (is (eq :regular (ts:language-symbol-type *python* id))))
  (let ((id (ts:language-symbol-id *python* "def" :named nil)))
    (is (integerp id))
    (is (eq :anonymous (ts:language-symbol-type *python* id))))
  (is (null (ts:language-symbol-id *python* "no_such_node_type")))
  (let ((id (ts:language-field-id *python* "name")))
    (is (integerp id))
    (is (string= "name" (ts:language-field-name *python* id))))
  (is (null (ts:language-field-id *python* "no_such_field")))
  (is (listp (ts:language-supertypes *python*))))

(test language-not-found
  (signals ts:language-not-found
    (ts:load-language "surely-no-such-language"))
  (signals ts:language-not-found
    (ts:load-language "bogus" :library "/nonexistent/libtree-sitter-bogus.so")))

;;; ---------------------------------------------------------------------------
;;; Parsing

(python-test parse-string
  (let* ((tree (parse))
         (root (ts:tree-root-node tree)))
    (is (eq *python* (ts:tree-language tree)))
    (is (string= "module" (ts:node-type root)))
    (is (not (ts:node-has-error-p root)))
    (is (= 3 (ts:node-child-count root)))
    (is (string= *source* (ts:node-text root)))
    (is (eq tree (ts:node-tree root)))))

(python-test parse-with-parser-object
  (let ((parser (ts:make-parser)))
    (is (null (ts:parser-language parser)))
    (signals ts:parse-failure (ts:parse-string parser "x = 1"))
    (setf (ts:parser-language parser) "python")
    (is (eq *python* (ts:parser-language parser)))
    (is (string= "module"
                 (ts:node-type (ts:tree-root-node (ts:parse-string parser "x = 1")))))
    ;; A parser can be reused.
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))
    (ts:parser-reset parser)
    (ts:free parser)
    (signals ts:use-after-free (ts:parse-string parser "x = 1"))))

(python-test parse-octets-and-file
  (let ((octets (babel:string-to-octets *source* :encoding :utf-8)))
    (is (string= (ts:node-string (root))
                 (ts:node-string (ts:tree-root-node (ts:parse-octets *python* octets)))))
    (uiop:with-temporary-file (:pathname path :stream stream :type "py"
                               :element-type '(unsigned-byte 8))
      (write-sequence octets stream)
      (finish-output stream)
      :close-stream
      (is (string= (ts:node-string (root))
                   (ts:node-string (ts:tree-root-node (ts:parse-file *python* path))))))))

(python-test syntax-errors
  (let ((root (root "def (:")))
    (is (ts:node-has-error-p root))
    (is (find-node root "ERROR"))
    (is (ts:node-error-p (find-node root "ERROR")))))

(python-test non-ascii-source
  ;; Offsets are bytes: "é" takes two of them.
  (let* ((root (root "é = 'ü'"))
         (name (find-node root "identifier"))
         (string (find-node root "string")))
    (is (string= "é" (ts:node-text name)))
    (is (= 0 (ts:node-start-byte name)))
    (is (= 2 (ts:node-end-byte name)))
    (is (string= "'ü'" (ts:node-text string)))
    (is (= 5 (ts:node-start-byte string)))
    (is (point= (ts:node-start-point string) 0 5))))

(python-test included-ranges
  (let* ((source "xxxxx a = 1 yyyyy")
         (range (ts:make-range :start-point (ts:make-point 0 6)
                               :end-point (ts:make-point 0 11)
                               :start-byte 6 :end-byte 11))
         (parser (ts:make-parser *python*)))
    (setf (ts:parser-included-ranges parser) (list range))
    (is (equalp (list range) (ts:parser-included-ranges parser)))
    (let* ((tree (ts:parse-string parser source))
           (root (ts:tree-root-node tree)))
      (is (not (ts:node-has-error-p root)))
      (is (string= "a = 1" (ts:node-text (find-node root "assignment"))))
      (is (equalp (list range) (ts:tree-included-ranges tree))))
    (setf (ts:parser-included-ranges parser) nil)
    (is (ts:node-has-error-p (ts:tree-root-node (ts:parse-string parser source))))))

;;; ---------------------------------------------------------------------------
;;; Parsing from a reader function, progress and cancellation

(defun chunk-reader (source chunk-size &optional record)
  "A reader for PARSE-INPUT that hands out SOURCE a few octets at a time.
RECORD, if given, is called with each offset and point requested."
  (let ((octets (babel:string-to-octets source :encoding :utf-8)))
    (lambda (offset point)
      (when record (funcall record offset point))
      (when (< offset (length octets))
        (subseq octets offset (min (length octets) (+ offset chunk-size)))))))

(python-test parse-input
  (let ((expected (ts:node-string (root))))
    (dolist (size '(1 7 4096))
      (let ((tree (ts:parse-input *python* (chunk-reader *source* size))))
        (is (string= expected (ts:node-string (ts:tree-root-node tree))))
        (is (eq *python* (ts:tree-language tree)))))
    ;; A reader may return strings, and may be used with a parser object.
    (let ((parser (ts:make-parser *python*)))
      (is (string= expected
                   (ts:node-string
                    (ts:tree-root-node
                     (ts:parse-input parser
                                     (lambda (offset point)
                                       (declare (ignore point))
                                       (when (< offset (length *source*))
                                         (subseq *source* offset)))))))))
    ;; An empty document.
    (is (string= "(module)"
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-input *python* (constantly nil))))))))

(python-test parse-input-points-and-text
  ;; The reader is told the point of every offset it is asked for.
  (let* ((source (format nil "é = 1~%def f():~%    return 'ü'~%"))
         (requests '())
         (tree (ts:parse-input *python*
                               (chunk-reader source 5
                                             (lambda (offset point)
                                               (push (cons offset point) requests))))))
    (is (not (ts:node-has-error-p (ts:tree-root-node tree))))
    (is (> (length requests) 3))
    (is (every (lambda (request)
                 (equalp (cdr request) (ts:byte-offset-point source (car request))))
               requests))
    ;; No text is attached unless the caller supplies it.
    (signals ts:missing-source (ts:node-text (ts:tree-root-node tree)))
    (setf (ts:tree-source tree) (babel:string-to-octets source :encoding :utf-8))
    (is (string= "'ü'" (ts:node-text (find-node (ts:tree-root-node tree) "string"))))))

(python-test parse-input-incremental
  (let* ((old-source "x = 1")
         (new-source "x = 10 + y")
         (tree (ts:parse-input *python* (chunk-reader old-source 3))))
    (ts:tree-edit tree (ts:make-input-edit
                        :start-byte 5 :old-end-byte 5 :new-end-byte 10
                        :start-point (ts:make-point 0 5)
                        :old-end-point (ts:make-point 0 5)
                        :new-end-point (ts:make-point 0 10)))
    (is (string= (ts:node-string (root new-source))
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-input *python* (chunk-reader new-source 3)
                                   :old-tree tree)))))))

(python-test parse-input-reader-error
  (let ((parser (ts:make-parser *python*))
        (calls 0))
    (signals division-by-zero
      (ts:parse-input parser (lambda (offset point)
                               (declare (ignore offset point))
                               (if (< (incf calls) 3)
                                   "x = 1; "
                                   (error 'division-by-zero)))))
    ;; The parser is left in a usable state.
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))))

(defparameter *long-source*
  (apply #'concatenate 'string (loop repeat 2000 collect *source*)))

(python-test parse-progress
  (let* ((offsets '())
         (tree (ts:parse-string *python* *long-source*
                                :progress (lambda (offset has-error)
                                            (declare (ignore has-error))
                                            (push offset offsets)
                                            nil))))
    (is (typep tree 'ts:tree))
    (is (= 6000 (ts:node-child-count (ts:tree-root-node tree))))
    (is (plusp (length offsets)))
    (is (apply #'>= offsets))           ; pushed, so newest first
    (is (<= (first offsets) (length *long-source*))))
  ;; The same through a reader function.
  (let ((calls 0))
    (is (typep (ts:parse-input *python* (chunk-reader *long-source* 1000)
                               :progress (lambda (offset has-error)
                                           (declare (ignore offset has-error))
                                           (incf calls)
                                           nil))
               'ts:tree))
    (is (plusp calls))))

(python-test parse-cancellation
  (let ((parser (ts:make-parser *python*))
        (calls 0))
    (flet ((stop-after (limit)
             (lambda (offset has-error)
               (declare (ignore has-error))
               (incf calls)
               (> offset limit))))
      (is (null (ts:parse-string parser *long-source* :progress (stop-after 10000))))
      (is (plusp calls))
      ;; Asked again, the parser carries on from where it stopped.
      (let ((tree (ts:parse-string parser *long-source*)))
        (is (= 6000 (ts:node-child-count (ts:tree-root-node tree)))))
      ;; After a reset it can parse something else.
      (is (null (ts:parse-input parser (chunk-reader *long-source* 500)
                                :progress (stop-after 10000))))
      (ts:parser-reset parser)
      (is (string= "(module (pass_statement))"
                   (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))))
  ;; With a language instead of a parser, cancelling just returns NIL.
  (is (null (ts:parse-string *python* *long-source* :progress (constantly t))))
  ;; An error in the progress function is signalled to the caller.
  (signals division-by-zero
    (ts:parse-string *python* *long-source*
                     :progress (lambda (offset has-error)
                                 (declare (ignore offset has-error))
                                 (error 'division-by-zero)))))

;;; ---------------------------------------------------------------------------
;;; Parse states and lookahead

(python-test lookahead
  (let* ((state (ts:node-parse-state (find-node (root) "identifier")))
         (names (ts:lookahead-symbol-names *python* state)))
    (is (consp names))
    (is (every #'stringp names))
    (let ((iterator (ts:make-lookahead-iterator *python* state))
          (seen '()))
      (is (eq *python* (ts:lookahead-iterator-language iterator)))
      (loop while (ts:lookahead-iterator-next iterator)
            do (let ((symbol (ts:lookahead-iterator-symbol iterator)))
                 (is (string= (ts:lookahead-iterator-symbol-name iterator)
                              (ts:language-symbol-name *python* symbol)))
                 (push (ts:lookahead-iterator-symbol-name iterator) seen)))
      (is (equal names (reverse seen)))
      ;; Reset and go round again.
      (is (eq iterator (ts:lookahead-iterator-reset iterator state)))
      (is (ts:lookahead-iterator-next iterator))
      (is (string= (first names) (ts:lookahead-iterator-symbol-name iterator)))
      (signals ts:invalid-parse-state
        (ts:lookahead-iterator-reset iterator 65535))
      (ts:free iterator)
      (signals ts:use-after-free (ts:lookahead-iterator-next iterator)))))

(python-test lookahead-after-keyword
  ;; After `def' the grammar wants a name.
  (let* ((def (ts:node-child (ts:node-child (root) 0) 0))
         (names (ts:lookahead-symbol-names *python* (ts:node-next-parse-state def))))
    (is (string= "def" (ts:node-type def)))
    (is (member "identifier" names :test #'string=))
    (is (not (member "def" names :test #'string=)))))

(python-test parse-states
  (signals ts:invalid-parse-state
    (ts:make-lookahead-iterator *python* 65535))
  (signals ts:invalid-parse-state
    (ts:lookahead-symbol-names *python* (ts:language-state-count *python*)))
  (let* ((def (ts:node-child (ts:node-child (root) 0) 0)))
    (is (= (ts:node-next-parse-state def)
           (ts:language-next-state *python* (ts:node-parse-state def)
                                   (ts:node-symbol def))))))

;;; ---------------------------------------------------------------------------
;;; Nodes

(python-test node-kinds
  (let* ((root (root))
         (function (ts:node-child root 0))
         (def (ts:node-child function 0))
         (comment (ts:node-child root 2)))
    (is (string= "function_definition" (ts:node-type function)))
    (is (string= "function_definition" (ts:node-grammar-type function)))
    (is (= (ts:node-symbol function)
           (ts:language-symbol-id *python* "function_definition")))
    (is (eq *python* (ts:node-language function)))
    (is (ts:node-named-p function))
    (is (string= "def" (ts:node-type def)))
    (is (not (ts:node-named-p def)))
    (is (string= "comment" (ts:node-type comment)))
    (is (ts:node-extra-p comment))
    (is (not (ts:node-extra-p function)))
    (is (not (ts:node-missing-p function)))
    (is (not (ts:node-error-p function)))
    (is (not (ts:node-has-changes-p function)))
    (is (integerp (ts:node-parse-state function)))
    (is (integerp (ts:node-next-parse-state function)))))

(python-test node-positions
  (let* ((function (ts:node-child (root) 0))
         (name (ts:node-child-by-field-name function "name"))
         (range (ts:node-range name)))
    (is (= 4 (ts:node-start-byte name)))
    (is (= 7 (ts:node-end-byte name)))
    (is (point= (ts:node-start-point name) 0 4))
    (is (point= (ts:node-end-point name) 0 7))
    (is (point= (ts:node-end-point function) 1 16))
    (is (= 4 (ts:range-start-byte range)))
    (is (= 7 (ts:range-end-byte range)))
    (is (point= (ts:range-start-point range) 0 4))
    (is (string= "add" (ts:node-text name)))))

(python-test node-navigation
  (let* ((root (root))
         (function (ts:node-child root 0))
         (statement (ts:node-child root 1))
         (name (ts:node-child-by-field-name function :|name|)))
    (is (null (ts:node-parent root)))
    (is (ts:node-eq root (ts:node-parent function)))
    (is (ts:node-eq function (ts:node-parent name)))
    (is (not (ts:node-eq function statement)))
    (is (null (ts:node-child root 99)))
    (is (null (ts:node-child-by-field-name function "no_such_field")))
    (is (ts:node-eq name (ts:node-child-by-field-id
                          function (ts:language-field-id *python* "name"))))
    (is (string= "name" (ts:node-field-name-for-child function 1)))
    (is (null (ts:node-field-name-for-child function 0)))
    (is (string= "name" (ts:node-field-name-for-named-child function 0)))
    ;; siblings
    (is (ts:node-eq statement (ts:node-next-sibling function)))
    (is (ts:node-eq function (ts:node-prev-sibling statement)))
    (is (null (ts:node-prev-sibling function)))
    (is (string= "parameters" (ts:node-type (ts:node-next-named-sibling name))))
    (is (null (ts:node-prev-named-sibling name)))
    (is (string= "def" (ts:node-type (ts:node-prev-sibling name))))
    ;; children
    (is (= 5 (ts:node-child-count function)))
    (is (= 3 (ts:node-named-child-count function)))
    (is (equal '("def" "identifier" "parameters" ":" "block")
               (mapcar #'ts:node-type (ts:node-children function))))
    (is (equal '("identifier" "parameters" "block")
               (mapcar #'ts:node-type (ts:node-named-children function))))
    (is (ts:node-eq name (ts:node-named-child function 0)))
    (is (ts:node-eq function (ts:node-child-with-descendant root name)))
    (let ((types '()))
      (ts:do-children (child function :named t)
        (push (ts:node-type child) types))
      (is (equal '("block" "parameters" "identifier") types)))))

(python-test node-descendants
  (let* ((root (root))
         (function (ts:node-child root 0)))
    (is (= (ts:node-descendant-count root)
           (let ((count 0))
             (ts:do-tree (node root) (incf count))
             count)))
    (is (string= "add" (ts:node-text (ts:node-descendant-for-byte-range root 4 7))))
    (is (string= "identifier"
                 (ts:node-type (ts:node-named-descendant-for-byte-range root 5 5))))
    (is (string= "add"
                 (ts:node-text (ts:node-descendant-for-point-range
                                root (ts:make-point 0 4) (ts:make-point 0 7)))))
    (is (string= "return a + b"
                 (ts:node-text (ts:node-named-descendant-for-point-range
                                root (ts:make-point 1 4) (ts:make-point 1 16)))))
    (is (ts:node-eq function (ts:node-first-child-for-byte root 0)))
    (is (string= "expression_statement"
                 (ts:node-type (ts:node-first-named-child-for-byte root 35))))))

(python-test node-printing
  (is (string= "(module (expression_statement (assignment left: (identifier) right: (integer))))"
               (ts:node-string (root "x = 1"))))
  (is (equal '(:module
               (:expression-statement
                (:assignment :left (:identifier) :right (:integer))))
             (ts:node-sexp (root "x = 1"))))
  (is (equal '(:module
               (:expression-statement
                (:assignment :left (:identifier "x") :right (:integer "1"))))
             (ts:node-sexp (root "x = 1") :text t)))
  (is (search "module [0, 0] - [0, 5]"
              (princ-to-string (root "x = 1")))))

(python-test tree-walk
  (let ((named '()) (depths '()))
    (ts:do-tree (node (root "x = 1") :named t :depth depth)
      (push (ts:node-type node) named)
      (push depth depths))
    (is (equal '("module" "expression_statement" "assignment" "identifier" "integer")
               (reverse named)))
    (is (equal '(0 1 2 3 3) (reverse depths))))
  (let ((all '()))
    (ts:map-tree (lambda (node depth)
                   (declare (ignore depth))
                   (push (ts:node-type node) all))
                 (root "x = 1"))
    (is (equal '("module" "expression_statement" "assignment" "identifier" "=" "integer")
               (reverse all))))
  ;; A walk stays inside the node it started on.
  (let ((count 0))
    (ts:do-tree (node (find-node (root) "parameters") :named t)
      (incf count))
    (is (= 3 count))))

;;; ---------------------------------------------------------------------------
;;; Tree cursors

(python-test cursor-movement
  (let* ((root (root))
         (cursor (ts:make-cursor root)))
    (is (ts:node-eq root (ts:cursor-node cursor)))
    (is (= 0 (ts:cursor-depth cursor)))
    (is (not (ts:cursor-goto-parent cursor)))
    (is (not (ts:cursor-goto-next-sibling cursor)))
    (is (ts:cursor-goto-first-child cursor))
    (is (string= "function_definition" (ts:node-type (ts:cursor-node cursor))))
    (is (null (ts:cursor-field-name cursor)))
    (is (null (ts:cursor-field-id cursor)))
    (is (ts:cursor-goto-first-child cursor))
    (is (ts:cursor-goto-next-sibling cursor))
    (is (string= "name" (ts:cursor-field-name cursor)))
    (is (= (ts:language-field-id *python* "name") (ts:cursor-field-id cursor)))
    (is (= 2 (ts:cursor-depth cursor)))
    (is (ts:cursor-goto-previous-sibling cursor))
    (is (string= "def" (ts:node-type (ts:cursor-node cursor))))
    (is (not (ts:cursor-goto-previous-sibling cursor)))
    (is (ts:cursor-goto-parent cursor))
    (is (ts:cursor-goto-last-child cursor))
    (is (string= "block" (ts:node-type (ts:cursor-node cursor))))
    (is (ts:cursor-goto-parent cursor))
    (is (ts:cursor-goto-parent cursor))
    (is (ts:node-eq root (ts:cursor-node cursor)))))

(python-test cursor-jumps
  (let* ((root (root))
         (cursor (ts:make-cursor root)))
    (is (= 1 (ts:cursor-goto-first-child-for-byte cursor 35)))
    (is (string= "expression_statement" (ts:node-type (ts:cursor-node cursor))))
    (ts:cursor-reset cursor root)
    (is (= 0 (ts:cursor-goto-first-child-for-point cursor (ts:make-point 1 4))))
    (is (string= "function_definition" (ts:node-type (ts:cursor-node cursor))))
    (ts:cursor-reset cursor root)
    (is (null (ts:cursor-goto-first-child-for-byte cursor 10000)))
    (ts:cursor-goto-descendant cursor 2)
    (is (= 2 (ts:cursor-descendant-index cursor)))
    (is (string= "def" (ts:node-type (ts:cursor-node cursor))))
    (let ((copy (ts:cursor-copy cursor)))
      (is (ts:node-eq (ts:cursor-node cursor) (ts:cursor-node copy)))
      (ts:cursor-goto-next-sibling copy)
      (is (not (ts:node-eq (ts:cursor-node cursor) (ts:cursor-node copy))))
      (ts:free copy)
      (signals ts:use-after-free (ts:cursor-node copy)))))

;;; ---------------------------------------------------------------------------
;;; Editing and incremental parsing

(python-test incremental-parse
  (let* ((old-source "x = 1")
         (new-source "x = 10 + y")
         (tree (parse old-source))
         (old-root (ts:tree-root-node tree)))
    (ts:tree-edit tree (ts:make-input-edit
                        :start-byte 5 :old-end-byte 5 :new-end-byte 10
                        :start-point (ts:byte-offset-point old-source 5)
                        :old-end-point (ts:byte-offset-point old-source 5)
                        :new-end-point (ts:byte-offset-point new-source 10)))
    (is (ts:node-has-changes-p (ts:tree-root-node tree)))
    ;; The old text no longer describes the edited tree.
    (signals ts:missing-source (ts:node-text old-root))
    (let* ((new-tree (ts:parse-string *python* new-source :old-tree tree))
           (new-root (ts:tree-root-node new-tree)))
      (is (not (ts:node-has-error-p new-root)))
      (is (string= "10 + y" (ts:node-text (find-node new-root "binary_operator"))))
      (is (string= (ts:node-string new-root) (ts:node-string (root new-source))))
      (let ((changes (ts:tree-changed-ranges tree new-tree)))
        (is (consp changes))
        (is (every #'ts:range-p changes))
        (is (<= (ts:range-start-byte (first changes)) 5))
        (is (= 10 (ts:range-end-byte (first (last changes)))))))))

(test byte-offset-point
  (is (point= (ts:byte-offset-point "abc" 0) 0 0))
  (is (point= (ts:byte-offset-point "abc" 2) 0 2))
  (is (point= (ts:byte-offset-point (format nil "ab~%cd") 3) 1 0))
  (is (point= (ts:byte-offset-point (format nil "ab~%cd~%") 6) 2 0))
  ;; Columns are bytes, and offsets past the end are clamped.
  (is (point= (ts:byte-offset-point "éa" 2) 0 2))
  (is (point= (ts:byte-offset-point "abc" 99) 0 3)))

(python-test node-edit
  ;; A node held across an edit is brought up to date with NODE-EDIT.
  (let* ((source "a = 1; bb = 2")
         (tree (parse source))
         (later (find-node (ts:node-named-child (ts:tree-root-node tree) 1) "identifier"))
         (earlier (find-node (ts:tree-root-node tree) "identifier"))
         ;; Insert "long_" at the very start.
         (edit (ts:make-input-edit :start-byte 0 :old-end-byte 0 :new-end-byte 5
                                   :start-point (ts:make-point 0 0)
                                   :old-end-point (ts:make-point 0 0)
                                   :new-end-point (ts:make-point 0 5))))
    (is (= 7 (ts:node-start-byte later)))
    (ts:tree-edit tree edit)
    (is (eq later (ts:node-edit later edit)))
    (is (= 12 (ts:node-start-byte later)))
    (is (= 14 (ts:node-end-byte later)))
    (is (point= (ts:node-start-point later) 0 12))
    (is (string= "identifier" (ts:node-type later)))
    ;; Text inserted right before a node moves that node too.
    (ts:node-edit earlier edit)
    (is (= 5 (ts:node-start-byte earlier)))
    (is (= 6 (ts:node-end-byte earlier)))))

;;; ---------------------------------------------------------------------------
;;; Lifetime

(python-test tree-copy-and-free
  (let* ((tree (parse "x = 1"))
         (copy (ts:tree-copy tree))
         (node (ts:tree-root-node tree)))
    (ts:free tree)
    (ts:free tree)                      ; freeing twice is harmless
    (signals ts:use-after-free (ts:tree-root-node tree))
    (signals ts:use-after-free (ts:node-type node))
    (signals ts:use-after-free (ts:node-child node 0))
    (is (search "detached" (princ-to-string node)))
    (is (string= "x = 1" (ts:node-text (ts:tree-root-node copy))))))

(python-test with-freeing
  (let (escaped)
    (ts:with-freeing ((parser (ts:make-parser *python*))
                      (tree (ts:parse-string parser "pass")))
      (setf escaped tree)
      (is (string= "module" (ts:node-type (ts:tree-root-node tree)))))
    (signals ts:use-after-free (ts:tree-root-node escaped))))

(python-test nodes-keep-their-tree-alive
  (let ((nodes (loop repeat 50
                     collect (ts:node-child (root "alpha = beta") 0))))
    (tg:gc :full t)
    (is (every (lambda (node) (string= "alpha = beta" (ts:node-text node)))
               nodes))))

;;; ---------------------------------------------------------------------------
;;; Queries

(defparameter *query-source*
  "(function_definition name: (identifier) @function)
(call function: (identifier) @callee arguments: (argument_list (_) @argument))
(comment) @comment")

(defun capture-texts (captures)
  (mapcar (lambda (capture)
            (list (ts:capture-name capture)
                  (ts:node-text (ts:capture-node capture))))
          captures))

(python-test query-inspection
  (let ((query (ts:make-query *python* *query-source*)))
    (is (eq *python* (ts:query-language query)))
    (is (= 3 (ts:query-pattern-count query)))
    (is (= 4 (ts:query-capture-count query)))
    (is (equal '("function" "callee" "argument" "comment")
               (ts:query-capture-names query)))
    (is (string= "callee" (ts:query-capture-name query 1)))
    (is (eq :one (ts:query-capture-quantifier query 0 0)))
    (is (eq :zero (ts:query-capture-quantifier query 0 1)))
    (is (= 0 (ts:query-pattern-start-byte query 0)))
    (is (< (ts:query-pattern-start-byte query 1) (ts:query-pattern-end-byte query 1)))
    (is (ts:query-pattern-rooted-p query 0))
    (is (not (ts:query-pattern-non-local-p query 0)))
    (is (null (ts:query-predicates query 0)))))

(python-test query-matches
  (let* ((query (ts:make-query *python* *query-source*))
         (matches (ts:query-matches query (root))))
    (is (equal '(0 1 1 2) (mapcar #'ts:match-pattern-index matches)))
    (is (equal '(("function" "add"))
               (capture-texts (ts:match-captures (first matches)))))
    (is (equal '(("callee" "add") ("argument" "1"))
               (capture-texts (ts:match-captures (second matches)))))
    (is (string= "add" (ts:node-text (ts:match-capture (second matches) "callee"))))
    (is (null (ts:match-capture (second matches) "function")))
    (is (equal '("2") (mapcar #'ts:node-text
                              (ts:match-capture-all (third matches) "argument"))))
    (let ((count 0))
      (ts:do-query-matches (match query (root))
        (incf count)
        (when (= count 2) (return)))
      (is (= 2 count)))))

(python-test query-captures
  (let ((query (ts:make-query *python* *query-source*)))
    ;; The call pattern matches once per argument, so @callee comes up twice.
    (is (equal '(("function" "add") ("callee" "add") ("callee" "add")
                 ("argument" "1") ("argument" "2") ("comment" "# sum"))
               (capture-texts (ts:query-captures query (root)))))))

(python-test query-ranges
  (let ((query (ts:make-query *python* "(identifier) @id"))
        (root (root)))
    (is (= 7 (length (ts:query-captures query root))))
    (is (equal '(("id" "total") ("id" "add"))
               (capture-texts (ts:query-captures query root :start-byte 32))))
    (is (equal '(("id" "add") ("id" "a") ("id" "b"))
               (capture-texts (ts:query-captures query root :end-byte 13))))
    (is (equal '(("id" "a") ("id" "b"))
               (capture-texts
                (ts:query-captures query root
                                   :start-point (ts:make-point 1 0)
                                   :end-point (ts:make-point 2 0)))))
    (is (null (ts:query-matches query root :max-start-depth 0)))))

(python-test query-predicates
  (flet ((ids (pattern &optional (source "alpha = 1; Beta = 2; alpha = Beta"))
           (mapcar #'second
                   (capture-texts
                    (ts:query-captures (ts:make-query *python* pattern)
                                       (root source))))))
    (is (equal '("alpha" "Beta" "alpha" "Beta") (ids "(identifier) @id")))
    (is (equal '("alpha" "alpha") (ids "((identifier) @id (#eq? @id \"alpha\"))")))
    (is (equal '("Beta" "Beta") (ids "((identifier) @id (#not-eq? @id \"alpha\"))")))
    (is (equal '("Beta" "Beta") (ids "((identifier) @id (#match? @id \"^[A-Z]\"))")))
    (is (equal '("alpha" "alpha")
               (ids "((identifier) @id (#not-match? @id \"^[A-Z]\"))")))
    (is (equal '("alpha" "Beta" "alpha" "Beta")
               (ids "((identifier) @id (#any-of? @id \"alpha\" \"Beta\"))")))
    (is (equal '("alpha" "alpha")
               (ids "((identifier) @id (#not-any-of? @id \"Beta\" \"gamma\"))")))
    ;; Comparing two captures with each other.
    (is (equal '("x" "x")
               (ids "((assignment left: (identifier) @id right: (identifier) @id2)
                      (#eq? @id @id2))"
                    "x = y; x = x")))
    ;; Unknown predicates and directives accept every match.
    (is (equal '("alpha" "Beta" "alpha" "Beta")
               (ids "((identifier) @id (#set! kind \"name\"))"))))
  (let ((query (ts:make-query *python* "((identifier) @id (#eq? @id \"alpha\"))")))
    (is (equal '(("eq?" (:capture "id") "alpha")) (ts:query-predicates query 0)))
    ;; Predicates can be switched off.
    (is (= 2 (length (ts:query-matches query (root "alpha = Beta") :predicates nil))))
    (is (= 1 (length (ts:query-matches query (root "alpha = Beta")))))))

(python-test query-custom-predicate
  (let ((ts:*predicate-handlers* (let ((table (make-hash-table :test 'equal)))
                                   (maphash (lambda (k v) (setf (gethash k table) v))
                                            ts:*predicate-handlers*)
                                   table)))
    (ts:define-predicate "longer-than?" (match capture length)
      (every (lambda (node) (> (length (ts:node-text node)) (parse-integer length)))
             (ts:match-capture-all match (second capture))))
    (is (equal '(("id" "total"))
               (capture-texts
                (ts:query-captures
                 (ts:make-query *python* "((identifier) @id (#longer-than? @id \"3\"))")
                 (root)))))))

(python-test query-disable
  (let ((query (ts:make-query *python* *query-source*)))
    (ts:query-disable-capture query "argument")
    (ts:query-disable-pattern query 2)
    (is (equal '(("function" "add") ("callee" "add"))
               (capture-texts (ts:query-captures query (root)))))))

(python-test query-errors
  (flet ((query-error (source)
           (handler-case (progn (ts:make-query *python* source) nil)
             (ts:query-syntax-error (e) e))))
    (let ((e (query-error "(function_definition name: (nope) @x)")))
      (is (eq :node-type (ts:query-error-kind e)))
      (is (= 28 (ts:query-error-offset e)))
      (is (search "nope" (princ-to-string e))))
    (is (eq :syntax (ts:query-error-kind (query-error "(identifier"))))
    (is (eq :field (ts:query-error-kind (query-error "(identifier nope: (_))"))))
    (is (eq :capture (ts:query-error-kind
                      (query-error "((identifier) @a (#eq? @b \"x\"))")))))
  (let ((query (ts:make-query *python* "(identifier) @id")))
    (ts:free query)
    (signals ts:use-after-free (ts:query-matches query (root)))))
