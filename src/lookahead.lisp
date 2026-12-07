;;;; lookahead.lisp -- parse states and lookahead iterators
;;;;
;;;; A lookahead iterator lists the symbols that are valid in a given parse
;;;; state.  With the parse state of an ERROR or MISSING node this tells you
;;;; what the parser would have accepted there.

(in-package #:tree-sitter)

(defun language-next-state (language state symbol)
  "The parse state reached from STATE by the numeric SYMBOL.  Combined with a
lookahead iterator this is used to generate completion suggestions."
  (ffi:ts-language-next-state (language-pointer language) state symbol))

(defclass lookahead-iterator (foreign-object)
  ((language :initarg :language :reader lookahead-iterator-language
             :documentation "The LANGUAGE the iterator is for."))
  (:documentation "Iterates over the symbols that are valid in a parse state."))

(defmethod destructor ((iterator lookahead-iterator))
  (lambda (pointer) (ffi:ts-lookahead-iterator-delete pointer)))

(defun make-lookahead-iterator (language state)
  "An iterator over the symbols valid in the parse STATE of LANGUAGE (a
LANGUAGE or a language name).  It starts before the first symbol: call
LOOKAHEAD-ITERATOR-NEXT to advance.  Signals INVALID-PARSE-STATE if STATE is
not a state of the language."
  (let* ((language (ensure-language language))
         (pointer (ffi:ts-lookahead-iterator-new (language-pointer language) state)))
    (when (cffi:null-pointer-p pointer)
      (error 'invalid-parse-state :state state :language (language-name language)))
    (make-instance 'lookahead-iterator :pointer pointer :language language)))

(defun lookahead-iterator-next (iterator)
  "Advance ITERATOR to the next symbol.  Returns false when there are no more."
  (ffi:ts-lookahead-iterator-next (pointer iterator)))

(defun lookahead-iterator-symbol (iterator)
  "The numeric symbol ITERATOR is on."
  (ffi:ts-lookahead-iterator-current-symbol (pointer iterator)))

(defun lookahead-iterator-symbol-name (iterator)
  "The name of the symbol ITERATOR is on."
  (ffi:ts-lookahead-iterator-current-symbol-name (pointer iterator)))

(defun lookahead-iterator-reset (iterator state &optional language)
  "Restart ITERATOR on the parse STATE, optionally switching it to LANGUAGE.
Signals INVALID-PARSE-STATE if STATE is not a state of the language.
Returns ITERATOR."
  (let ((language (if language
                      (ensure-language language)
                      (lookahead-iterator-language iterator))))
    (unless (ffi:ts-lookahead-iterator-reset (pointer iterator)
                                             (language-pointer language) state)
      (error 'invalid-parse-state :state state :language (language-name language)))
    (setf (slot-value iterator 'language) language)
    iterator))

(defun lookahead-symbol-names (language state)
  "List of the names of the symbols that are valid in the parse STATE of
LANGUAGE.  For example, with the state of an ERROR node:

  (lookahead-symbol-names (node-language node) (node-parse-state node))"
  (with-freeing ((iterator (make-lookahead-iterator language state)))
    (loop while (lookahead-iterator-next iterator)
          collect (lookahead-iterator-symbol-name iterator))))
