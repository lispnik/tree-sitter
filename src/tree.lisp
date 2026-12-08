;;;; tree.lisp -- syntax trees

(in-package #:tree-sitter)

(defclass tree (foreign-object)
  ((language :initarg :language :reader tree-language
             :documentation "The LANGUAGE the tree was parsed with.")
   (source :initarg :source :initform nil :accessor tree-source
           :documentation "The octets the tree was parsed from, or NIL.")
   (encoding :initarg :encoding :initform :utf-8 :reader tree-encoding
             :documentation "The encoding of the source: :UTF-8, :UTF-16LE or
:UTF-16BE.")
   (edited-source :initform nil :accessor %tree-edited-source
                  :documentation "The source as it was before the first
TREE-EDIT, for working out what an edit changed.")
   (highlightings :initform '() :accessor %tree-highlightings
                  :documentation "What highlighting this tree has left behind
for the next time, by highlighter; see highlight.lisp."))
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

(defun tree-root-node-with-offset (tree offset-bytes offset-point)
  "The root node of TREE, with every position shifted forward by OFFSET-BYTES
and by the POINT OFFSET-POINT.  This is for a tree parsed from a piece of a
larger document: nodes reached from this root report positions in the whole
document.  NODE-TEXT cannot be used on them."
  (adopt (ffi:ts-tree-root-node-with-offset (pointer tree) offset-bytes
                                            offset-point)
         tree))

(defun call-with-file-descriptor (function pathname mode)
  "Call FUNCTION with a C file descriptor for PATHNAME, opened with the fopen
MODE and closed afterwards."
  (let ((file (cffi:foreign-funcall "fopen"
                                    :string (uiop:native-namestring pathname)
                                    :string mode :pointer)))
    (when (cffi:null-pointer-p file)
      (error 'file-error :pathname pathname))
    (unwind-protect
         (funcall function (cffi:foreign-funcall "fileno" :pointer file :int))
      (cffi:foreign-funcall "fclose" :pointer file :int))))

(defun tree-dot-graph (tree &optional pathname)
  "A drawing of TREE in the DOT language of Graphviz.  It is written to the
file PATHNAME if that is given, and returned as a string otherwise."
  (flet ((write-graph (pathname)
           (call-with-file-descriptor
            (lambda (fd) (ffi:ts-tree-print-dot-graph (pointer tree) fd))
            pathname "w")))
    (if pathname
        (progn (write-graph pathname)
               pathname)
        (uiop:with-temporary-file (:pathname temporary :type "dot")
          (write-graph temporary)
          (uiop:read-file-string temporary :external-format :utf-8)))))

(defun tree-copy (tree)
  "A shallow copy of TREE.  Copies are cheap and, unlike a single tree, may be
used from another thread."
  (make-instance 'tree :pointer (ffi:ts-tree-copy (pointer tree))
                       :language (tree-language tree)
                       :source (tree-source tree)
                       :encoding (tree-encoding tree)))

(defun tree-edit (tree edit)
  "Tell TREE about a source change described by the INPUT-EDIT EDIT, so that
it can be passed as :OLD-TREE to a later parse.  The tree's stored source is
dropped, since it no longer matches the node positions.  Returns TREE."
  (cffi:with-foreign-object (c-edit '(:struct ffi:ts-input-edit))
    (ffi:write-input-edit edit c-edit)
    (ffi:ts-tree-edit (pointer tree) c-edit))
  (when (tree-source tree)
    (setf (%tree-edited-source tree) (tree-source tree)))
  (setf (tree-source tree) nil)
  tree)

(defun point-edit (point byte-offset edit)
  "Where a position ends up after the INPUT-EDIT EDIT.  The position is given
as a POINT and the BYTE-OFFSET of the same place.  Returns the new point and
the new byte offset; POINT is not modified.  This keeps positions held outside
a tree, such as marks in an editor, in step with the text."
  (cffi:with-foreign-objects ((c-point '(:struct ffi:ts-point))
                              (c-byte :uint32)
                              (c-edit '(:struct ffi:ts-input-edit)))
    (ffi:write-point point c-point)
    (setf (cffi:mem-ref c-byte :uint32) byte-offset)
    (ffi:write-input-edit edit c-edit)
    (ffi:ts-point-edit c-point c-byte c-edit)
    (values (ffi:read-point c-point) (cffi:mem-ref c-byte :uint32))))

(defun range-edit (range edit)
  "The RANGE that RANGE becomes after the INPUT-EDIT EDIT.  RANGE is not
modified."
  (cffi:with-foreign-objects ((c-range '(:struct ffi:ts-range))
                              (c-edit '(:struct ffi:ts-input-edit)))
    (ffi:write-range range c-range)
    (ffi:write-input-edit edit c-edit)
    (ffi:ts-range-edit c-range c-edit)
    (ffi:read-range c-range)))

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
