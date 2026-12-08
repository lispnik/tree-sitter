;;;; folds.lisp -- the parts of a document that can be folded away
;;;;
;;;; A folds query, by the convention editors share, captures as @fold each
;;;; node that can be collapsed to its first line.  (#trim! @fold) leaves
;;;; the blank lines at the end of the node out of the fold, and
;;;; (#offset! @fold ...) moves its ends; see directives.lisp.

(in-package #:tree-sitter)

(defstruct (fold (:constructor make-fold (start-row end-row node)))
  "A stretch of lines that can be folded: START-ROW stays visible and the
lines after it up to and including END-ROW are hidden.  NODE is the node the
fold is for."
  (start-row 0 :type fixnum :read-only t)
  (end-row 0 :type fixnum :read-only t)
  (node nil :read-only t))

(defmethod print-object ((fold fold) stream)
  (print-unreadable-object (fold stream :type t)
    (format stream "~A, rows ~D to ~D" (node-type (fold-node fold))
            (fold-start-row fold) (fold-end-row fold))))

(defun fold-capture-p (name)
  (or (string= name "fold")
      (and (> (length name) 5) (string= "fold." name :end2 5))))

(defun tree-folds (query tree &key start-byte end-byte)
  "The FOLDs that the folds QUERY finds in TREE, a TREE or a node, ordered by
their first row, outer folds before the folds inside them.  A node captured
as @fold makes a fold if it covers more than one line; several nodes that
cover the same lines make one fold, for the outermost of them.

START-BYTE and END-BYTE limit the search to part of the document."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (document (make-document (node-tree root)))
         (seen (make-hash-table :test 'equal))
         (folds '()))
    (do-query-matches (match query root :start-byte start-byte :end-byte end-byte)
      (dolist (capture (match-captures match))
        (when (fold-capture-p (capture-name capture))
          (let* ((node (capture-node capture))
                 (extent (adjusted-extent query match (capture-name capture)
                                          node document))
                 (start (point-row (third extent)))
                 (end-point (fourth extent))
                 ;; A node that ends at the start of a line does not reach it.
                 (end (if (and (zerop (point-column end-point))
                               (> (point-row end-point) start))
                          (1- (point-row end-point))
                          (point-row end-point)))
                 (key (cons start end))
                 (known (gethash key seen)))
            (when (> end start)
              (cond ((null known)
                     (let ((fold (make-fold start end node)))
                       (setf (gethash key seen) fold)
                       (push fold folds)))
                    ;; Keep the outermost node for these lines.
                    ((and (<= (node-start-byte node)
                              (node-start-byte (fold-node known)))
                          (>= (node-end-byte node)
                              (node-end-byte (fold-node known)))
                          (not (node-eq node (fold-node known))))
                     (let ((fold (make-fold start end node)))
                       (setf (gethash key seen) fold
                             folds (substitute fold known folds))))))))))
    (sort folds (lambda (a b)
                  (or (< (fold-start-row a) (fold-start-row b))
                      (and (= (fold-start-row a) (fold-start-row b))
                           (> (fold-end-row a) (fold-end-row b))))))))
