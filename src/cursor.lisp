;;;; cursor.lisp -- tree cursors

(in-package #:tree-sitter)

(defclass cursor (foreign-object)
  ((tree :initarg :tree :reader cursor-tree))
  (:documentation "A tree cursor: a position in a tree that can be moved
around more efficiently than by going from node to node.  A cursor never
moves above the node it was created on."))

(defmethod destructor ((cursor cursor))
  (lambda (pointer)
    (ffi:ts-tree-cursor-delete pointer)
    (cffi:foreign-free pointer)))

(declaim (inline cursor-pointer))
(defun cursor-pointer (cursor)
  (pointer (cursor-tree cursor))
  (pointer cursor))

(defun make-cursor (node)
  "A new cursor positioned on NODE."
  (make-instance 'cursor :pointer (ffi:ts-tree-cursor-new (live node))
                         :tree (ffi:node-owner node)))

(defun cursor-copy (cursor)
  "A new cursor at the same position as CURSOR."
  (make-instance 'cursor :pointer (ffi:ts-tree-cursor-copy (cursor-pointer cursor))
                         :tree (cursor-tree cursor)))

(defun cursor-reset (cursor node)
  "Reposition CURSOR to start at NODE.  Returns CURSOR."
  (ffi:ts-tree-cursor-reset (cursor-pointer cursor) (live node))
  (setf (slot-value cursor 'tree) (ffi:node-owner node))
  cursor)

(defun cursor-reset-to (cursor other)
  "Move CURSOR to the position of the cursor OTHER, including the node OTHER
started on.  Unlike CURSOR-COPY this allocates nothing.  Returns CURSOR."
  (ffi:ts-tree-cursor-reset-to (cursor-pointer cursor) (cursor-pointer other))
  (setf (slot-value cursor 'tree) (cursor-tree other))
  cursor)

(defun cursor-node (cursor)
  "The node CURSOR is on."
  (adopt (ffi:ts-tree-cursor-current-node (cursor-pointer cursor))
         (cursor-tree cursor)))

(defun cursor-field-name (cursor)
  "The field name of the node CURSOR is on, or NIL."
  (ffi:ts-tree-cursor-current-field-name (cursor-pointer cursor)))

(defun cursor-field-id (cursor)
  "The numeric field id of the node CURSOR is on, or NIL."
  (let ((id (ffi:ts-tree-cursor-current-field-id (cursor-pointer cursor))))
    (if (zerop id) nil id)))

(defun cursor-goto-parent (cursor)
  "Move CURSOR to the parent node.  Returns false if there is none."
  (ffi:ts-tree-cursor-goto-parent (cursor-pointer cursor)))

(defun cursor-goto-next-sibling (cursor)
  "Move CURSOR to the next sibling.  Returns false if there is none."
  (ffi:ts-tree-cursor-goto-next-sibling (cursor-pointer cursor)))

(defun cursor-goto-previous-sibling (cursor)
  "Move CURSOR to the previous sibling.  Returns false if there is none."
  (ffi:ts-tree-cursor-goto-previous-sibling (cursor-pointer cursor)))

(defun cursor-goto-first-child (cursor)
  "Move CURSOR to the first child.  Returns false if there is none."
  (ffi:ts-tree-cursor-goto-first-child (cursor-pointer cursor)))

(defun cursor-goto-last-child (cursor)
  "Move CURSOR to the last child.  Returns false if there is none."
  (ffi:ts-tree-cursor-goto-last-child (cursor-pointer cursor)))

(defun cursor-goto-descendant (cursor index)
  "Move CURSOR to the INDEXth descendant of its starting node, where 0 is that
node itself.  Returns CURSOR."
  (ffi:ts-tree-cursor-goto-descendant (cursor-pointer cursor) index)
  cursor)

(defun cursor-goto-first-child-for-byte (cursor byte)
  "Move CURSOR to the first child that contains or starts after BYTE.
Returns the index of that child, or NIL if there is none."
  (let ((index (ffi:ts-tree-cursor-goto-first-child-for-byte
                (cursor-pointer cursor) byte)))
    (if (minusp index) nil index)))

(defun cursor-goto-first-child-for-point (cursor point)
  "Move CURSOR to the first child that contains or starts after POINT.
Returns the index of that child, or NIL if there is none."
  (let ((index (ffi:ts-tree-cursor-goto-first-child-for-point
                (cursor-pointer cursor) point)))
    (if (minusp index) nil index)))

(defun cursor-descendant-index (cursor)
  "The index of the node CURSOR is on among the descendants of its starting
node."
  (ffi:ts-tree-cursor-current-descendant-index (cursor-pointer cursor)))

(defun cursor-depth (cursor)
  "How far below its starting node CURSOR is."
  (ffi:ts-tree-cursor-current-depth (cursor-pointer cursor)))
