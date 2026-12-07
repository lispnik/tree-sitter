;;;; node.lisp -- syntax nodes

(in-package #:tree-sitter)

(defun node-tree (node)
  "The TREE that NODE belongs to."
  (ffi:node-owner node))

(defmacro define-node-function (name (&rest parameters) ffi-function result
                                documentation)
  "Define NAME as a wrapper around FFI-FUNCTION applied to a node and
PARAMETERS.  RESULT is :VALUE, or :NODE when the C function returns a node
that must be attached to the same tree (and mapped to NIL when null)."
  (let ((call `(,ffi-function (live node) ,@parameters)))
    `(defun ,name (node ,@parameters)
       ,documentation
       ,(ecase result
          (:value call)
          (:node `(adopt ,call (ffi:node-owner node)))))))

;;; Identity and kind

(define-node-function node-type () ffi:ts-node-type :value
  "The node's type as a string, e.g. \"function_definition\".")
(define-node-function node-symbol () ffi:ts-node-symbol :value
  "The node's type as a numeric id.")
(define-node-function node-grammar-type () ffi:ts-node-grammar-type :value
  "The node's type as it appears in the grammar, ignoring aliases.")
(define-node-function node-grammar-symbol () ffi:ts-node-grammar-symbol :value
  "The node's numeric type as it appears in the grammar, ignoring aliases.")

(defun node-language (node)
  "The LANGUAGE that was used to parse NODE."
  (wrap-language (ffi:ts-node-language (live node))))

(define-node-function node-named-p () ffi:ts-node-is-named :value
  "True if NODE corresponds to a named rule of the grammar, rather than to a
literal token.")
(define-node-function node-missing-p () ffi:ts-node-is-missing :value
  "True if the parser inserted NODE to recover from an error.")
(define-node-function node-extra-p () ffi:ts-node-is-extra :value
  "True if NODE is an extra, such as a comment, that may appear anywhere.")
(define-node-function node-error-p () ffi:ts-node-is-error :value
  "True if NODE is an ERROR node.")
(define-node-function node-has-error-p () ffi:ts-node-has-error :value
  "True if NODE is or contains a syntax error.")
(define-node-function node-has-changes-p () ffi:ts-node-has-changes :value
  "True if NODE was touched by a TREE-EDIT.")
(define-node-function node-parse-state () ffi:ts-node-parse-state :value
  "The parse state of NODE.")
(define-node-function node-next-parse-state () ffi:ts-node-next-parse-state :value
  "The parse state after NODE.")

;;; Position

(define-node-function node-start-byte () ffi:ts-node-start-byte :value
  "Byte offset at which NODE starts.")
(define-node-function node-end-byte () ffi:ts-node-end-byte :value
  "Byte offset just past the end of NODE.")
(define-node-function node-start-point () ffi:ts-node-start-point :value
  "The POINT at which NODE starts.")
(define-node-function node-end-point () ffi:ts-node-end-point :value
  "The POINT just past the end of NODE.")

(defun node-range (node)
  "The RANGE covered by NODE."
  (make-range :start-point (node-start-point node)
              :end-point (node-end-point node)
              :start-byte (node-start-byte node)
              :end-byte (node-end-byte node)))

(defun node-text (node)
  "The source text of NODE.  Signals MISSING-SOURCE if the tree has no source
attached, as happens after TREE-EDIT."
  (let* ((tree (ffi:node-owner (live node)))
         (source (tree-source tree)))
    (unless source
      (error 'missing-source :tree tree))
    (babel:octets-to-string source :start (min (node-start-byte node) (length source))
                                   :end (min (node-end-byte node) (length source))
                                   :encoding (tree-encoding tree))))

(defun node-string (node)
  "The S-expression tree-sitter prints for NODE, as a string."
  (let ((pointer (ffi:ts-node-string (live node))))
    (unwind-protect (cffi:foreign-string-to-lisp pointer :encoding :utf-8)
      (ffi:free pointer))))

;;; Navigation

(define-node-function node-parent () ffi:ts-node-parent :node
  "The parent of NODE, or NIL for the root.")
(define-node-function node-child (index) ffi:ts-node-child :node
  "The child of NODE at INDEX, counting all children, or NIL.")
(define-node-function node-named-child (index) ffi:ts-node-named-child :node
  "The named child of NODE at INDEX, or NIL.")
(define-node-function node-child-count () ffi:ts-node-child-count :value
  "Number of children of NODE.")
(define-node-function node-named-child-count () ffi:ts-node-named-child-count :value
  "Number of named children of NODE.")
(define-node-function node-child-by-field-id (field-id)
  ffi:ts-node-child-by-field-id :node
  "The child of NODE in the field with numeric FIELD-ID, or NIL.")
(define-node-function node-field-name-for-child (index)
  ffi:ts-node-field-name-for-child :value
  "The field name of the child of NODE at INDEX, or NIL.")
(define-node-function node-field-name-for-named-child (index)
  ffi:ts-node-field-name-for-named-child :value
  "The field name of the named child of NODE at INDEX, or NIL.")
(define-node-function node-next-sibling () ffi:ts-node-next-sibling :node
  "The sibling after NODE, or NIL.")
(define-node-function node-prev-sibling () ffi:ts-node-prev-sibling :node
  "The sibling before NODE, or NIL.")
(define-node-function node-next-named-sibling () ffi:ts-node-next-named-sibling :node
  "The named sibling after NODE, or NIL.")
(define-node-function node-prev-named-sibling () ffi:ts-node-prev-named-sibling :node
  "The named sibling before NODE, or NIL.")
(define-node-function node-first-child-for-byte (byte)
  ffi:ts-node-first-child-for-byte :node
  "The first child of NODE that contains or starts after BYTE, or NIL.")
(define-node-function node-first-named-child-for-byte (byte)
  ffi:ts-node-first-named-child-for-byte :node
  "The first named child of NODE that contains or starts after BYTE, or NIL.")
(define-node-function node-descendant-count () ffi:ts-node-descendant-count :value
  "Number of descendants of NODE, including NODE itself.")
(define-node-function node-descendant-for-byte-range (start end)
  ffi:ts-node-descendant-for-byte-range :node
  "The smallest node within NODE that spans bytes START to END.")
(define-node-function node-named-descendant-for-byte-range (start end)
  ffi:ts-node-named-descendant-for-byte-range :node
  "The smallest named node within NODE that spans bytes START to END.")
(define-node-function node-descendant-for-point-range (start end)
  ffi:ts-node-descendant-for-point-range :node
  "The smallest node within NODE that spans the points START to END.")
(define-node-function node-named-descendant-for-point-range (start end)
  ffi:ts-node-named-descendant-for-point-range :node
  "The smallest named node within NODE that spans the points START to END.")

(defun node-child-by-field-name (node name)
  "The child of NODE in the field NAME (a string designator), or NIL."
  (with-utf8 (pointer length (string name))
    (adopt (ffi:ts-node-child-by-field-name (live node) pointer length)
           (ffi:node-owner node))))

(defun node-child-with-descendant (node descendant)
  "The child of NODE that contains DESCENDANT, or NIL."
  (adopt (ffi:ts-node-child-with-descendant (live node) (live descendant))
         (ffi:node-owner node)))

(defun node-eq (a b)
  "True if A and B are the same node of the same tree."
  (and (= (ffi:node-id a) (ffi:node-id b))
       (= (ffi:node-tree-address a) (ffi:node-tree-address b))
       (ffi:ts-node-eq (live a) (live b))))

(defun node-edit (node edit)
  "Update the positions stored in NODE for the INPUT-EDIT EDIT, so that a node
obtained before a TREE-EDIT stays usable afterwards.  Nodes fetched from the
tree after the edit are already up to date.  Returns NODE."
  (live node)
  (cffi:with-foreign-objects ((c-node '(:struct ffi:ts-node))
                              (c-edit '(:struct ffi:ts-input-edit)))
    (ffi:write-node node c-node)
    (ffi:write-input-edit edit c-edit)
    (ffi:ts-node-edit c-node c-edit)
    (let ((edited (ffi:read-node c-node)))
      (setf (ffi::node-c0 node) (ffi::node-c0 edited)
            (ffi::node-c1 node) (ffi::node-c1 edited)
            (ffi::node-c2 node) (ffi::node-c2 edited)
            (ffi::node-c3 node) (ffi::node-c3 edited))))
  node)

(defun node-children (node)
  "List of all children of NODE."
  (loop for i below (node-child-count node)
        collect (node-child node i)))

(defun node-named-children (node)
  "List of the named children of NODE."
  (loop for i below (node-named-child-count node)
        collect (node-named-child node i)))

(defmacro do-children ((child node &key named) &body body)
  "Run BODY with CHILD bound to each child of NODE in turn.  With NAMED true,
only named children are visited."
  (let ((parent (gensym "NODE")) (index (gensym "INDEX")) (named-p (gensym "NAMED")))
    `(let* ((,parent ,node)
            (,named-p ,named))
       (dotimes (,index (if ,named-p
                            (node-named-child-count ,parent)
                            (node-child-count ,parent)))
         (let ((,child (if ,named-p
                           (node-named-child ,parent ,index)
                           (node-child ,parent ,index))))
           ,@body)))))

(defmethod print-object ((node node) stream)
  (print-unreadable-object (node stream :type t)
    (let ((owner (ffi:node-owner node)))
      (if (and owner (%pointer owner))
          (let ((start (node-start-point node))
                (end (node-end-point node)))
            (format stream "~:[~S~;~A~] [~D, ~D] - [~D, ~D]"
                    (node-named-p node) (node-type node)
                    (point-row start) (point-column start)
                    (point-row end) (point-column end)))
          (write-string "detached" stream)))))

;;; Whole tree walks.  These use a raw tree cursor, the fastest way to visit
;;; every node.

(defun map-tree (function node &key named)
  "Call FUNCTION on NODE and on each of its descendants, in document order
(pre-order).  FUNCTION receives the node and its depth below NODE.  With NAMED
true, anonymous nodes are skipped."
  (let ((owner (ffi:node-owner (live node)))
        (cursor (ffi:ts-tree-cursor-new node))
        (depth 0))
    (unwind-protect
         (loop
           (let ((current (adopt (ffi:ts-tree-cursor-current-node cursor) owner)))
             (when (or (not named) (node-named-p current))
               (funcall function current depth)))
           (cond ((ffi:ts-tree-cursor-goto-first-child cursor)
                  (incf depth))
                 (t
                  (loop
                    (when (zerop depth) (return-from map-tree (values)))
                    (when (ffi:ts-tree-cursor-goto-next-sibling cursor) (return))
                    (ffi:ts-tree-cursor-goto-parent cursor)
                    (decf depth)
                    (when (zerop depth) (return-from map-tree (values)))))))
      (ffi:ts-tree-cursor-delete cursor)
      (cffi:foreign-free cursor))))

(defmacro do-tree ((node root &key named (depth (gensym "DEPTH"))) &body body)
  "Run BODY with NODE bound to ROOT and then to each descendant of ROOT, in
document order.  DEPTH names a variable bound to the node's depth below ROOT."
  `(block nil
     (map-tree (lambda (,node ,depth)
                 (declare (ignorable ,node ,depth))
                 ,@body)
               ,root :named ,named)))

(defun type-keyword (type)
  (intern (string-upcase (substitute #\- #\_ type)) :keyword))

(defun node-sexp (node &key text)
  "NODE as nested lists of the form (TYPE CHILD...), with node types turned
into keywords: \"binary_operator\" becomes :BINARY-OPERATOR.  Only named
nodes appear.  Children that sit in a field are preceded by the field name as
a keyword, e.g. (:ASSIGNMENT :LEFT (:IDENTIFIER) :RIGHT (:INTEGER)).  With
TEXT true, each leaf carries its source text: (:IDENTIFIER \"x\")."
  (let ((children '()))
    (dotimes (i (node-child-count node))
      (let ((child (node-child node i)))
        (when (node-named-p child)
          (let ((field (node-field-name-for-child node i)))
            (when field (push (type-keyword field) children)))
          (push (node-sexp child :text text) children))))
    (cons (type-keyword (node-type node))
          (if (and text (null children))
              (list (node-text node))
              (nreverse children)))))
