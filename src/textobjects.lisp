;;;; textobjects.lisp -- functions, classes, parameters and the like
;;;;
;;;; A text objects query, by the convention of nvim-treesitter-textobjects,
;;;; captures the parts of a document that an editor can select or move by:
;;;; @function.outer for a whole function and @function.inner for its body,
;;;; @class.outer, @parameter.inner, @comment.outer and so on.  The names are
;;;; the query's own; this library gives them no meaning.
;;;;
;;;; A text object need not be one node.  Several nodes that one match
;;;; captures under one name make an object that reaches from the first to
;;;; the last, and so does (#make-range! "name" @from @to).  (#offset! @name
;;;; start-row start-column end-row end-column) moves the ends of an object
;;;; and (#trim! @name) leaves blank text at its ends out; see
;;;; directives.lisp.

(in-package #:tree-sitter)

(defstruct (text-object (:constructor make-text-object
                            (name start-byte end-byte start-point end-point node)))
  "A part of a document that a text objects query names: its NAME, such as
\"function.outer\", and where it starts and ends.  NODE is the node it is,
or NIL if it is made of several nodes or was moved by #offset!."
  (name "" :type string :read-only t)
  (start-byte 0 :type fixnum :read-only t)
  (end-byte 0 :type fixnum :read-only t)
  (start-point nil :read-only t)
  (end-point nil :read-only t)
  (node nil :read-only t))

(defmethod print-object ((object text-object) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~A ~D-~D" (text-object-name object)
            (text-object-start-byte object) (text-object-end-byte object))))

(defun text-object-range (object)
  "The RANGE that OBJECT covers."
  (make-range :start-byte (text-object-start-byte object)
              :end-byte (text-object-end-byte object)
              :start-point (text-object-start-point object)
              :end-point (text-object-end-point object)))

(defun text-object-text (object tree)
  "The text of OBJECT in TREE, which must have its source text attached."
  (let* ((tree (if (typep tree 'tree) tree (node-tree tree)))
         (source (or (tree-source tree) (error 'missing-source :tree tree))))
    (babel:octets-to-string source
                            :start (min (text-object-start-byte object) (length source))
                            :end (min (text-object-end-byte object) (length source))
                            :encoding (tree-encoding tree))))

(defun match-text-objects (query match document)
  "The text objects of MATCH as an alist from name to a list of an extent
(a list of start byte, end byte, start point and end point) and the node the
object is, if it is one node as the query found it."
  (let ((objects '()))
    (flet ((capture-name-of (argument)
             (and (consp argument) (second argument))))
      ;; Captures: several nodes under one name reach from first to last.
      (dolist (capture (match-captures match))
        (let ((name (capture-name capture)))
          (unless (or (assoc name objects :test #'string=)
                      (char= #\_ (char name 0)))
            (let ((nodes (match-capture-all match name))
                  (changed nil))
              (push (list name
                          (extents-union
                           (mapcar (lambda (node)
                                     (multiple-value-bind (extent moved)
                                         (adjusted-extent query match name node
                                                          document)
                                       (when moved (setf changed t))
                                       extent))
                                   nodes))
                          (and (null (rest nodes)) (not changed) (first nodes)))
                    objects)))))
      (dolist (predicate (query-predicates query (match-pattern-index match)))
        (destructuring-bind (name &rest arguments) predicate
          (when (and (string= name "make-range!") (stringp (first arguments)))
            (let* ((from (capture-name-of (second arguments)))
                   (to (capture-name-of (third arguments)))
                   (nodes (append (and from (match-capture-all match from))
                                  (and to (match-capture-all match to)))))
              (when nodes
                (setf objects (remove (first arguments) objects
                                      :key #'first :test #'string=))
                (push (list (first arguments)
                            (extents-union (mapcar #'node-extent nodes))
                            (and (null (rest nodes)) (first nodes)))
                      objects)))))))
    objects))

(defun text-object-wanted-p (name wanted)
  (cond ((null wanted) t)
        ((stringp wanted) (string= name wanted))
        (t (member name wanted :test #'string=))))

(defun text-object-precedes-p (a b)
  (or (< (text-object-start-byte a) (text-object-start-byte b))
      (and (= (text-object-start-byte a) (text-object-start-byte b))
           (> (text-object-end-byte a) (text-object-end-byte b)))))

(defun tree-text-objects (query tree &key name start-byte end-byte)
  "The TEXT-OBJECTs that the text objects QUERY finds in TREE, a TREE or a
node, ordered by where they start, outer objects before the objects inside
them.  NAME limits the result to the objects of one name, such as
\"function.outer\", or of a list of names.  START-BYTE and END-BYTE limit
the search to the syntax that meets that part of the document."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (document (make-document (node-tree root)))
         (seen (make-hash-table :test 'equal))
         (objects '()))
    (do-query-matches (match query root :start-byte start-byte :end-byte end-byte)
      (loop for (object-name extent node) in (match-text-objects query match document)
            do (destructuring-bind (start end start-point end-point) extent
                 (let ((key (list object-name start end)))
                   (when (and (text-object-wanted-p object-name name)
                              (not (gethash key seen)))
                     (setf (gethash key seen) t)
                     (push (make-text-object object-name start end
                                             start-point end-point node)
                           objects))))))
    (sort objects #'text-object-precedes-p)))

(defun text-object-at (query tree name byte &key lookahead)
  "The smallest text object of NAME, a name or a list of names, that the
text objects QUERY finds around BYTE in TREE, or NIL.  An object is around a
byte from its first byte up to but not including the one after its last.
With LOOKAHEAD true, if nothing is around BYTE the nearest object that starts
after it is returned."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (limit (node-end-byte root))
         (around (remove-if-not
                  (lambda (object)
                    (and (<= (text-object-start-byte object) byte)
                         (< byte (text-object-end-byte object))))
                  (tree-text-objects query root :name name
                                                :start-byte (min byte limit)
                                                :end-byte (min (1+ byte) limit)))))
    (cond (around
           (reduce (lambda (a b)
                     (if (<= (- (text-object-end-byte a) (text-object-start-byte a))
                             (- (text-object-end-byte b) (text-object-start-byte b)))
                         a
                         b))
                   around))
          (lookahead
           (next-text-object query root name byte)))))

(defun next-text-object (query tree name byte &key (edge :start))
  "The first text object of NAME that starts after BYTE in TREE, or with
EDGE :END the first that ends after it.  NIL if there is none."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (position (ecase edge
                     (:start #'text-object-start-byte)
                     (:end #'text-object-end-byte)))
         (best nil))
    (dolist (object (tree-text-objects query root :name name
                                                  :start-byte (min byte (node-end-byte root)))
                    best)
      (when (and (> (funcall position object) byte)
                 (or (null best)
                     (< (funcall position object) (funcall position best))))
        (setf best object)))))

(defun previous-text-object (query tree name byte &key (edge :start))
  "The last text object of NAME that starts before BYTE in TREE, or with
EDGE :END the last that ends before it.  NIL if there is none."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (position (ecase edge
                     (:start #'text-object-start-byte)
                     (:end #'text-object-end-byte)))
         (best nil))
    (dolist (object (tree-text-objects query root :name name
                                                  :end-byte (min byte (node-end-byte root)))
                    best)
      (when (and (< (funcall position object) byte)
                 (or (null best)
                     (>= (funcall position object) (funcall position best))))
        (setf best object)))))
