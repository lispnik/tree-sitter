;;;; locals.lisp -- scopes, definitions and references
;;;;
;;;; A "locals" query marks up a syntax tree with three kinds of capture, by
;;;; the convention that tree-sitter's own tools follow:
;;;;
;;;;   @local.scope             a node that opens a scope
;;;;   @local.definition        a node that introduces a name
;;;;   @local.definition-value  in the same pattern, the value given to it
;;;;   @local.reference         a node that uses a name
;;;;
;;;; A pattern for a scope may say (#set! local.scope-inherits false) to stop
;;;; names of the enclosing scopes from being visible inside it.  Definition
;;;; captures may carry a kind, as in @local.definition.function.
;;;;
;;;; ANALYZE-LOCALS runs such a query and works out which definition each
;;;; reference refers to.  With the result bound to *LOCALS*, the assertions
;;;; (#is? local) and (#is-not? local) in other queries take effect.

(in-package #:tree-sitter)

(defstruct (local-scope (:conc-name scope-) (:copier nil))
  "A region of the tree in which names are looked up together."
  (node nil :read-only t)
  (parent nil)
  (inherits-p t :read-only t)
  (definitions '()))

(defstruct (local-definition (:conc-name definition-) (:copier nil))
  "A place where a name is introduced."
  (name "" :type string :read-only t)
  (node nil :read-only t)
  (kind nil :read-only t)
  (value-node nil :read-only t)
  (scope nil)
  (references '()))

(defstruct (local-reference (:conc-name reference-) (:copier nil))
  "A use of a name, and the definition it refers to, if one was found."
  (name "" :type string :read-only t)
  (node nil :read-only t)
  (scope nil)
  (definition nil))

(defmethod print-object ((scope local-scope) stream)
  (print-unreadable-object (scope stream :type t)
    (format stream "~A, ~D definition~:P"
            (node-type (scope-node scope)) (length (scope-definitions scope)))))

(defmethod print-object ((definition local-definition) stream)
  (print-unreadable-object (definition stream :type t)
    (let ((point (node-start-point (definition-node definition))))
      (format stream "~A~@[ (~A)~] [~D, ~D], ~D reference~:P"
              (definition-name definition) (definition-kind definition)
              (point-row point) (point-column point)
              (length (definition-references definition))))))

(defmethod print-object ((reference local-reference) stream)
  (print-unreadable-object (reference stream :type t)
    (let ((point (node-start-point (reference-node reference))))
      (format stream "~A [~D, ~D] ~:[unresolved~;resolved~]"
              (reference-name reference) (point-row point) (point-column point)
              (reference-definition reference)))))

(defclass locals ()
  ((tree :initarg :tree :reader locals-tree
         :documentation "The TREE that was analysed.")
   (root-scope :initarg :root-scope :reader locals-root-scope
               :documentation "The scope of the node the analysis started on.")
   (scopes :initarg :scopes :reader locals-scopes
           :documentation "All LOCAL-SCOPEs, outermost first.")
   (definitions :initarg :definitions :reader locals-definitions
                :documentation "All LOCAL-DEFINITIONs, in document order.")
   (references :initarg :references :reader locals-references
               :documentation "All LOCAL-REFERENCEs, in document order.")
   (definition-table :initarg :definition-table :reader %definition-table)
   (reference-table :initarg :reference-table :reader %reference-table))
  (:documentation "What ANALYZE-LOCALS found out about a tree."))

(defmethod print-object ((locals locals) stream)
  (print-unreadable-object (locals stream :type t :identity t)
    (format stream "~D scope~:P, ~D definition~:P, ~D reference~:P"
            (length (locals-scopes locals))
            (length (locals-definitions locals))
            (length (locals-references locals)))))

(defvar *locals* nil
  "The LOCALS that (#is? local) and (#is-not? local) consult when a query is
run, or NIL, in which case those assertions are ignored.")

;;; ---------------------------------------------------------------------------
;;; Analysis

(defun capture-role (name)
  "What a capture named NAME means to the analysis: :SCOPE, :VALUE,
:REFERENCE, :DEFINITION with the definition's kind as a second value, or NIL."
  (flet ((prefixp (prefix)
           (and (>= (length name) (length prefix))
                (string= prefix name :end2 (length prefix)))))
    (cond ((string= name "local.scope") :scope)
          ((string= name "local.definition-value") :value)
          ((string= name "local.reference") :reference)
          ((string= name "local.definition") :definition)
          ((prefixp "local.definition.") (values :definition (subseq name 17)))
          ((prefixp "local.reference.") :reference)
          (t nil))))

(defun node-key (node)
  "A key that is the same for equal nodes of one tree."
  (ffi:node-id node))

(defun node-contains-p (outer inner)
  (and (<= (node-start-byte outer) (node-start-byte inner))
       (>= (node-end-byte outer) (node-end-byte inner))))

(defun scope-inherits-setting (query pattern-index)
  "False if the pattern says (#set! local.scope-inherits false)."
  (let ((setting (find "local.scope-inherits"
                       (query-property-settings query pattern-index)
                       :key #'property-key :test #'string=)))
    (not (and setting (equal "false" (property-value setting))))))

(defun nest-scopes (root scopes)
  "Set the parent of each of SCOPES, which must not include ROOT.  Returns
all the scopes, outermost first."
  (let ((sorted (sort scopes
                      (lambda (a b)
                        (let ((a (scope-node a)) (b (scope-node b)))
                          (or (< (node-start-byte a) (node-start-byte b))
                              (and (= (node-start-byte a) (node-start-byte b))
                                   (> (node-end-byte a) (node-end-byte b))))))))
        (stack (list root)))
    (dolist (scope sorted)
      (loop until (or (null (rest stack))
                      (node-contains-p (scope-node (first stack)) (scope-node scope)))
            do (pop stack))
      (setf (scope-parent scope) (first stack))
      (push scope stack))
    (cons root sorted)))

(defun innermost-scope (scopes node)
  "The last of SCOPES, which are ordered outermost first, that contains NODE."
  (let ((found (first scopes)))
    (dolist (scope (rest scopes) found)
      (when (> (node-start-byte (scope-node scope)) (node-start-byte node))
        (return found))
      (when (node-contains-p (scope-node scope) node)
        (setf found scope)))))

(defun visible-definition (reference)
  "The definition that REFERENCE refers to, or NIL.  Scopes are searched from
the innermost outwards, stopping after one that does not inherit.  A
definition counts if it comes before the reference and the reference is not
part of the value being given to it; the nearest such definition wins."
  (let ((name (reference-name reference))
        (start (node-start-byte (reference-node reference))))
    (loop for scope = (reference-scope reference) then (scope-parent scope)
          while scope
          do (let ((best nil))
               (dolist (definition (scope-definitions scope))
                 (let ((value (definition-value-node definition)))
                   (when (and (string= name (definition-name definition))
                              (<= (node-start-byte (definition-node definition)) start)
                              (or (null value) (>= start (node-end-byte value)))
                              (or (null best)
                                  (> (node-start-byte (definition-node definition))
                                     (node-start-byte (definition-node best)))))
                     (setf best definition))))
               (when best (return best)))
             (unless (scope-inherits-p scope) (return nil)))))

(defun analyze-locals (query node)
  "Run the locals QUERY on NODE and return a LOCALS object describing the
scopes under NODE, the names defined in them and what each reference refers
to.  NODE itself is always a scope.

QUERY marks nodes with the captures @local.scope, @local.definition (or
@local.definition.KIND), @local.definition-value and @local.reference.  A
scope pattern containing (#set! local.scope-inherits false) hides the names
of enclosing scopes.

A reference is resolved to the nearest earlier definition of the same name in
its own scope or, failing that, in the enclosing ones.  So a name used before
it is defined is left unresolved, as tree-sitter's own highlighter does.

The tree must have its source text attached."
  (let* ((root (make-local-scope :node node))
         (scopes '())
         (definitions '())
         (references '())
         (definition-table (make-hash-table))
         (reference-table (make-hash-table)))
    ;; Collect what the query marks.
    (do-query-matches (match query node)
      (let ((value (loop for capture in (match-captures match)
                         when (eq :value (capture-role (capture-name capture)))
                           return (capture-node capture))))
        (dolist (capture (match-captures match))
          (let ((captured (capture-node capture)))
            (multiple-value-bind (role kind) (capture-role (capture-name capture))
              (case role
                (:scope
                 (unless (node-eq captured node)
                   (push (make-local-scope
                          :node captured
                          :inherits-p (scope-inherits-setting
                                       query (match-pattern-index match)))
                         scopes)))
                (:definition
                 (unless (gethash (node-key captured) definition-table)
                   (let ((definition (make-local-definition
                                      :name (node-text captured) :node captured
                                      :kind kind :value-node value)))
                     (setf (gethash (node-key captured) definition-table) definition)
                     (push definition definitions))))
                (:reference
                 (unless (gethash (node-key captured) reference-table)
                   (let ((reference (make-local-reference
                                     :name (node-text captured) :node captured)))
                     (setf (gethash (node-key captured) reference-table) reference)
                     (push reference references))))))))))
    (flet ((in-document-order (items key)
             (stable-sort (nreverse items) #'<
                          :key (lambda (item) (node-start-byte (funcall key item))))))
      (setf scopes (nest-scopes root scopes)
            definitions (in-document-order definitions #'definition-node)
            references (in-document-order references #'reference-node)))
    ;; Put each definition in its scope.
    (dolist (definition definitions)
      (let ((scope (innermost-scope scopes (definition-node definition))))
        (setf (definition-scope definition) scope)
        (push definition (scope-definitions scope))))
    (dolist (scope scopes)
      (setf (scope-definitions scope) (nreverse (scope-definitions scope))))
    ;; Resolve the references.
    (dolist (reference references)
      (setf (reference-scope reference)
            (innermost-scope scopes (reference-node reference)))
      (let ((definition
              ;; A node that is itself a definition refers to itself.
              (or (gethash (node-key (reference-node reference)) definition-table)
                  (visible-definition reference))))
        (when definition
          (setf (reference-definition reference) definition)
          (push reference (definition-references definition)))))
    (dolist (definition definitions)
      (setf (definition-references definition)
            (nreverse (definition-references definition))))
    (make-instance 'locals :tree (node-tree node) :root-scope root
                           :scopes scopes :definitions definitions
                           :references references
                           :definition-table definition-table
                           :reference-table reference-table)))

;;; ---------------------------------------------------------------------------
;;; Questions about a node

(defun same-tree-p (locals node)
  (eq (locals-tree locals) (node-tree node)))

(defun node-local-reference (locals node)
  "The LOCAL-REFERENCE for NODE, if the locals query marked it as one."
  (and (same-tree-p locals node)
       (values (gethash (node-key node) (%reference-table locals)))))

(defun node-local-definition (locals node)
  "The LOCAL-DEFINITION that NODE is, or that NODE refers to, or NIL.  This
answers \"where is this name defined?\"."
  (and (same-tree-p locals node)
       (or (values (gethash (node-key node) (%definition-table locals)))
           (let ((reference (gethash (node-key node) (%reference-table locals))))
             (and reference (reference-definition reference))))))

(defun node-local-p (locals node)
  "True if NODE is the definition of a local name or a reference to one."
  (and (node-local-definition locals node) t))

(defun node-local-scope (locals node)
  "The innermost LOCAL-SCOPE that contains NODE, or NIL if NODE lies outside
the part of the tree that was analysed."
  (and (same-tree-p locals node)
       (node-contains-p (scope-node (locals-root-scope locals)) node)
       (innermost-scope (locals-scopes locals) node)))

;;; (#is? local) and (#is-not? local)

(define-property "local" (node property)
  (if *locals*
      (node-local-p *locals* node)
      :unknown))
