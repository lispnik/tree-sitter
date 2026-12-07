;;;; tree.lisp -- syntax trees

(in-package #:tree-sitter)

(defclass tree (foreign-object)
  ((language :initarg :language :reader tree-language
             :documentation "The LANGUAGE the tree was parsed with.")
   (source :initarg :source :initform nil :accessor tree-source
           :documentation "The UTF-8 octets the tree was parsed from, or NIL."))
  (:documentation "A syntax tree. Nodes keep their tree alive."))

(defmethod destructor ((tree tree))
  (lambda (pointer) (ffi:ts-tree-delete pointer)))

(defmethod print-object ((tree tree) stream)
  (print-unreadable-object (tree stream :type t :identity t)
    (format stream "~:[freed~;~:*~A~]"
            (and (%pointer tree) (language-name (tree-language tree))))))

(declaim (inline adopt live))

(defun adopt (node owner)
  "Attach the owning tree to NODE, a node fresh from the FFI.  The null node
becomes NIL."
  (if (zerop (ffi:node-id node))
      nil
      (progn (setf (ffi:node-owner node) owner)
             node)))

(defun live (node)
  "NODE, after checking that its tree has not been freed."
  (pointer (ffi:node-owner node))
  node)

(defun tree-root-node (tree)
  "The root node of TREE."
  (adopt (ffi:ts-tree-root-node (pointer tree)) tree))

(defun tree-copy (tree)
  "A shallow copy of TREE.  Copies are cheap and, unlike a single tree, may be
used from another thread."
  (make-instance 'tree :pointer (ffi:ts-tree-copy (pointer tree))
                       :language (tree-language tree)
                       :source (tree-source tree)))

(defun tree-edit (tree edit)
  "Tell TREE about a source change described by the INPUT-EDIT EDIT, so that
it can be passed as :OLD-TREE to a later parse.  The tree's stored source is
dropped, since it no longer matches the node positions.  Returns TREE."
  (cffi:with-foreign-object (c-edit '(:struct ffi:ts-input-edit))
    (ffi:write-input-edit edit c-edit)
    (ffi:ts-tree-edit (pointer tree) c-edit))
  (setf (tree-source tree) nil)
  tree)

(defun range-array-list (pointer count)
  (loop with size = (cffi:foreign-type-size '(:struct ffi:ts-range))
        for i below count
        collect (ffi:read-range (cffi:inc-pointer pointer (* i size)))))

(defun malloced-ranges (pointer count)
  (unwind-protect (range-array-list pointer count)
    (unless (cffi:null-pointer-p pointer)
      (ffi:free pointer))))

(defun tree-changed-ranges (old-tree new-tree)
  "List of RANGEs whose syntactic structure differs between OLD-TREE (which
must have been edited with TREE-EDIT) and NEW-TREE, parsed from it."
  (cffi:with-foreign-object (length :uint32)
    (let ((ranges (ffi:ts-tree-get-changed-ranges (pointer old-tree)
                                                  (pointer new-tree) length)))
      (malloced-ranges ranges (cffi:mem-ref length :uint32)))))

(defun tree-included-ranges (tree)
  "List of the RANGEs of the document that were parsed to make TREE."
  (cffi:with-foreign-object (length :uint32)
    (let ((ranges (ffi:ts-tree-included-ranges (pointer tree) length)))
      (malloced-ranges ranges (cffi:mem-ref length :uint32)))))
