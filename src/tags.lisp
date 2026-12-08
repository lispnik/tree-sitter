;;;; tags.lisp -- an index of the names a document defines and uses
;;;;
;;;; A tags query, by the convention of tree-sitter's own tags tool, captures
;;;;
;;;;   @definition.KIND   the whole of a definition: a function, a class ...
;;;;   @reference.KIND    the whole of a use: a call, an instantiation ...
;;;;   @name              within either, the node that is the name
;;;;   @doc               the documentation of a definition
;;;;
;;;; and may tidy the documentation with (#strip! @doc "regex") and
;;;; (#select-adjacent! @doc @definition.KIND).  If the query also marks
;;;; @local.scope and @local.definition, uses of local names are left out.

(in-package #:tree-sitter)

(defstruct (tag (:constructor make-tag (name kind definition-p node name-node
                                        line docs)))
  "A name that a document defines or uses.  KIND is what the query calls it,
such as \"function\" or \"call\"; NODE is the whole definition or use and
NAME-NODE the name within it; LINE is the line of text the name is on and
DOCS the documentation of a definition, or NIL."
  (name "" :type string :read-only t)
  (kind "" :type string :read-only t)
  (definition-p nil :read-only t)
  (node nil :read-only t)
  (name-node nil :read-only t)
  (line "" :type string :read-only t)
  (docs nil :read-only t))

(defmethod print-object ((tag tag) stream)
  (print-unreadable-object (tag stream :type t)
    (let ((point (node-start-point (tag-name-node tag))))
      (format stream "~A ~:[use~;definition~] of ~A [~D, ~D]"
              (tag-kind tag) (tag-definition-p tag) (tag-name tag)
              (point-row point) (point-column point)))))

(defun tag-role (capture-name)
  "For a capture named definition.KIND or reference.KIND, the kind and
whether it is a definition; otherwise NIL."
  (flet ((after (prefix)
           (and (> (length capture-name) (length prefix))
                (string= prefix capture-name :end2 (length prefix))
                (subseq capture-name (length prefix)))))
    (let ((definition (after "definition."))
          (reference (after "reference.")))
      (cond (definition (values definition t))
            (reference (values reference nil))))))

(defun line-of (node)
  "The line of text that NODE starts on, without the space around it."
  (let* ((tree (node-tree node))
         (source (or (tree-source tree) (error 'missing-source :tree tree)))
         (encoding (tree-encoding tree))
         (wide (member encoding '(:utf-16le :utf-16be)))
         (start (- (node-start-byte node) (point-column (node-start-point node))))
         (end (if wide
                  (multiple-value-bind (low high)
                      (if (eq encoding :utf-16le) (values 0 1) (values 1 0))
                    (loop for i from start below (1- (length source)) by 2
                          when (and (= 10 (aref source (+ i low)))
                                    (= 0 (aref source (+ i high))))
                            return i
                          finally (return (length source))))
                  (or (position 10 source :start start) (length source)))))
    (string-trim '(#\Space #\Tab #\Return)
                 (babel:octets-to-string source :start start :end end
                                                :encoding encoding))))

(defun adjacent-nodes (nodes anchor)
  "Those of NODES that sit on consecutive lines directly before or after
ANCHOR, in document order."
  (let ((before '()) (after '())
        (sorted (sort (copy-list nodes) #'< :key #'node-start-byte)))
    (let ((row (point-row (node-start-point anchor))))
      (dolist (node (reverse sorted))
        (when (and (<= (node-end-byte node) (node-start-byte anchor))
                   (<= (- row (point-row (node-end-point node))) 1))
          (push node before)
          (setf row (point-row (node-start-point node))))))
    (let ((row (point-row (node-end-point anchor))))
      (dolist (node sorted)
        (when (and (>= (node-start-byte node) (node-end-byte anchor))
                   (<= (- (point-row (node-start-point node)) row) 1))
          (push node after)
          (setf row (point-row (node-end-point node))))))
    (append before (nreverse after))))

(defun match-docs (query match)
  "The documentation that MATCH captured as @doc, with the query's #strip!
and #select-adjacent! directives applied, or NIL."
  (let ((nodes (match-capture-all match "doc"))
        (strips '()))
    (dolist (predicate (query-predicates query (match-pattern-index match)))
      (destructuring-bind (name &rest arguments) predicate
        (flet ((capture (argument) (and (consp argument) (second argument))))
          (cond ((and (string= name "strip!")
                      (equal "doc" (capture (first arguments)))
                      (stringp (second arguments)))
                 (push (second arguments) strips))
                ((and (string= name "select-adjacent!")
                      (equal "doc" (capture (first arguments)))
                      (capture (second arguments)))
                 (let ((anchor (match-capture match (capture (second arguments)))))
                   (when anchor
                     (setf nodes (adjacent-nodes nodes anchor)))))))))
    (when nodes
      (format nil "~{~A~^~%~}"
              (mapcar (lambda (node)
                        (let ((text (node-text node)))
                          (dolist (regex (reverse strips) text)
                            (setf text (ppcre:regex-replace-all regex text "")))))
                      nodes)))))

(defun tree-tags (query tree &key locals hoist start-byte end-byte)
  "The TAGs that the tags QUERY finds in TREE, a TREE or a node, in document
order: the names it defines and the names it uses.

A pattern of QUERY captures the whole definition or use as @definition.KIND
or @reference.KIND and its name as @name, and may capture documentation as
@doc.  There is one tag for a name: if it is matched as a definition and as
a use, it is a definition, and otherwise the first pattern to match it wins.

A pattern that says (#is-not? local) makes no tag for a name that is local
where it stands.  What is local is worked out from LOCALS, a locals query, or
from QUERY itself if it marks scopes and definitions in the manner of one;
HOIST is as for ANALYZE-LOCALS.  Without either, nothing is local.

START-BYTE and END-BYTE limit the search to part of the document.  The tree
must have its source text attached."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (locals (cond (locals
                        (analyze-locals locals root :hoist hoist))
                       ((some (lambda (name) (eq :definition (capture-role name)))
                              (query-capture-names query))
                        (analyze-locals query root :hoist hoist))))
         ;; The patterns whose name must not be local.
         (non-local (and locals
                         (loop for pattern below (query-pattern-count query)
                               when (find-if (lambda (property)
                                               (and (property-negated property)
                                                    (string= "local"
                                                             (property-key property))))
                                             (query-property-predicates query pattern))
                                 collect pattern)))
         (tags (make-hash-table))
         (order '()))
    (flet ((local-p (node name)
             (or (gethash (node-key node) (%definition-table locals))
                 (let ((scope (node-local-scope locals node)))
                   (and scope
                        (visible-definition
                         (make-local-reference :name name :node node
                                               :scope scope)))))))
      ;; The assertion is applied here, by name, whether or not the locals
      ;; query marks the node as a reference.
      (let ((*locals* nil))
        (do-query-matches (match query root :start-byte start-byte
                                            :end-byte end-byte)
          (let ((name-node (match-capture match "name"))
                (pattern (match-pattern-index match)))
            (when name-node
              (dolist (capture (match-captures match))
                (multiple-value-bind (kind definition-p)
                    (tag-role (capture-name capture))
                  (when kind
                    (let* ((name (node-text name-node))
                           (key (node-key name-node))
                           (known (gethash key tags)))
                      (unless (or (and (member pattern non-local)
                                       (local-p name-node name))
                                  ;; One tag for a name.
                                  (and known
                                       (if (eq (and definition-p t)
                                               (and (tag-definition-p (car known)) t))
                                           (<= (cdr known) pattern)
                                           (tag-definition-p (car known)))))
                        (unless known (push key order))
                        (setf (gethash key tags)
                              (cons (make-tag name kind definition-p
                                              (capture-node capture) name-node
                                              (line-of name-node)
                                              (and definition-p
                                                   (match-docs query match)))
                                    pattern))))))))))))
    (stable-sort (mapcar (lambda (key) (car (gethash key tags))) (nreverse order))
                 #'<
                 :key (lambda (tag) (node-start-byte (tag-name-node tag))))))
