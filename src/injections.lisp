;;;; injections.lisp -- text in one language inside another
;;;;
;;;; An injections query, written to the conventions of tree-sitter, says
;;;; which parts of a document are in another language: a pattern captures
;;;; the text as @injection.content and names the language either with
;;;; (#set! injection.language "name") or by capturing the node that names
;;;; it as @injection.language.  (#set! injection.self) stands for the
;;;; language of the document and (#set! injection.parent) for the language
;;;; the document is itself injected into; (#set! injection.combined) makes
;;;; one piece of all the text the pattern finds, and
;;;; (#set! injection.include-children) keeps the text of the children of
;;;; the content node.  (#downcase! @injection.language) lowers the name.
;;;;
;;;; The highlighter follows injections by itself.  What is here is for
;;;; anything else that wants the injected text or its syntax trees.

(in-package #:tree-sitter)

(defstruct (injection (:constructor make-injection (language ranges combined-p anchor)))
  "A piece of text in another language: the name of its LANGUAGE as the
injections query gave it, and the RANGES of the document it is made of, in
order.  COMBINED-P is true for a piece put together from all that a pattern
with injection.combined found."
  (language "" :type string :read-only t)
  (ranges '() :type list :read-only t)
  (combined-p nil :read-only t)
  (anchor nil :read-only t))

(defun injection-start-byte (injection)
  "The byte offset at which the first range of INJECTION starts."
  (range-start-byte (first (injection-ranges injection))))

(defun injection-end-byte (injection)
  "The byte offset at which the last range of INJECTION ends."
  (range-end-byte (first (last (injection-ranges injection)))))

(defmethod print-object ((injection injection) stream)
  (print-unreadable-object (injection stream :type t)
    (format stream "~A ~D-~D~:[~;, ~D ranges~]" (injection-language injection)
            (injection-start-byte injection) (injection-end-byte injection)
            (rest (injection-ranges injection))
            (length (injection-ranges injection)))))

(defun injection-text (injection tree)
  "The text of INJECTION in TREE, which must have its source text attached;
the text of its ranges one after another."
  (let* ((tree (if (typep tree 'tree) tree (node-tree tree)))
         (source (or (tree-source tree) (error 'missing-source :tree tree))))
    (format nil "~{~A~}"
            (mapcar (lambda (range)
                      (babel:octets-to-string
                       source
                       :start (min (range-start-byte range) (length source))
                       :end (min (range-end-byte range) (length source))
                       :encoding (tree-encoding tree)))
                    (injection-ranges injection)))))

(defun tree-injections (query tree &key start-byte end-byte parent)
  "The INJECTIONs that the injections QUERY finds in TREE, a TREE or a node,
ordered by where they start.  START-BYTE and END-BYTE limit the result to
the injections whose syntax meets that part of the document.  PARENT is the
name of the language that TREE is itself injected into, for patterns that
say injection.parent; without it they stand for the language of TREE."
  (let* ((root (if (typep tree 'tree) (tree-root-node tree) tree))
         (own (language-name (tree-language (node-tree root))))
         (ranges (and (or start-byte end-byte)
                      (list (cons (or start-byte 0)
                                  (or end-byte (node-end-byte root)))))))
    (multiple-value-bind (entries combined)
        (injection-entries query root ranges (combined-pattern-indexes query)
                           (lambda (kind name)
                             (ecase kind
                               (:self own)
                               (:parent (or parent own))
                               (:name name))))
      (sort (loop for entry in entries
                  collect (destructuring-bind (name anchor . content) entry
                            (make-injection name content
                                            (and (member entry combined) t)
                                            anchor)))
            (lambda (a b)
              (or (< (injection-start-byte a) (injection-start-byte b))
                  (and (= (injection-start-byte a) (injection-start-byte b))
                       (> (injection-end-byte a) (injection-end-byte b)))))))))

(defun find-injected-language (name)
  "The LANGUAGE for the NAME an injections query gave, or NIL if there is no
grammar of that name."
  (ignore-errors (load-language name)))

(defun parse-injection (injection tree &key language old-tree)
  "Parse the text of INJECTION, which was found in TREE, and return its
syntax tree, or NIL if there is no grammar for its language.  The positions
in the new tree are positions in the document, and it shares the source text
of TREE, which must have it attached.

LANGUAGE is the language to parse as; by default it is looked up by the name
the injection has.  OLD-TREE is an earlier tree for the same injection that
has been brought up to date with TREE-EDIT, to parse incrementally."
  (let* ((tree (if (typep tree 'tree) tree (node-tree tree)))
         (language (if language
                       (ensure-language language)
                       (find-injected-language (injection-language injection)))))
    (and language
         (parse-ranges language tree (injection-ranges injection) old-tree))))

(defun injected-trees (query tree &key (languages #'find-injected-language)
                                       queries start-byte end-byte)
  "Parse the text that the injections QUERY finds in TREE.  Returns a list
of conses of an INJECTION and its syntax tree, in the order of the document;
injections for which there is no grammar are left out.

LANGUAGES is a function from the name an injection has to its LANGUAGE, or
NIL if it is not to be parsed.  QUERIES is a function from a LANGUAGE to its
own injections query, or NIL; with it, the injected trees are searched for
injections in turn, down to *INJECTION-DEPTH-LIMIT* levels, and each of
those follows the injection it was found in."
  (labels ((walk (query tree parent depth start-byte end-byte)
             (loop for injection in (tree-injections query tree
                                                     :parent parent
                                                     :start-byte start-byte
                                                     :end-byte end-byte)
                   for language = (funcall languages (injection-language injection))
                   for injected = (and language
                                       (parse-injection injection tree
                                                        :language language))
                   when injected
                     collect (cons injection injected)
                     and append (let ((inner (and queries
                                                  (< depth *injection-depth-limit*)
                                                  (funcall queries
                                                           (tree-language injected)))))
                                  (and inner
                                       (walk inner injected
                                             (language-name (tree-language tree))
                                             (1+ depth) nil nil))))))
    (walk query (if (typep tree 'tree) tree (node-tree tree))
          nil 1 start-byte end-byte)))
