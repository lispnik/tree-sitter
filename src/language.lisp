;;;; language.lisp -- loading grammars and inspecting them

(in-package #:tree-sitter)

(defvar *library-directories* nil
  "Directories searched for grammar libraries (libtree-sitter-NAME.dylib/.so)
before the defaults in TREE-SITTER/FFI:*LIBRARY-DIRECTORIES* and the
TREE_SITTER_LIBDIR environment variable.")

(defclass language ()
  ((pointer :initarg :pointer :reader language-pointer)
   (name :initarg :name :reader language-name
         :documentation "The name the grammar was loaded as, e.g. \"python\"."))
  (:documentation "A tree-sitter grammar. Languages live for the whole session."))

(defmethod print-object ((language language) stream)
  (print-unreadable-object (language stream :type t)
    (format stream "~A (ABI ~D)" (language-name language)
            (language-abi-version language))))

(defvar *languages* (make-hash-table :test 'equal)
  "Loaded languages by name.")

(defvar *languages-lock*
  #+sbcl (sb-thread:make-mutex :name "tree-sitter languages")
  #-sbcl nil)

(defmacro with-languages-lock (&body body)
  #+sbcl `(sb-thread:with-recursive-lock (*languages-lock*) ,@body)
  #-sbcl `(progn ,@body))

(defun library-suffixes ()
  (cond ((uiop:os-macosx-p) '("dylib" "so"))
        ((uiop:os-windows-p) '("dll"))
        (t '("so" "dylib"))))

(defun search-directories ()
  (append (mapcar #'uiop:ensure-directory-pathname *library-directories*)
          (ffi:library-directories)))

(defun normalize-language-name (name)
  (substitute #\- #\_ (string-downcase (string name))))

(defun grammar-library-candidates (name)
  "Pathnames where the grammar library for NAME may live."
  (loop for directory in (search-directories)
        nconc (loop for suffix in (library-suffixes)
                    nconc (loop for prefix in '("libtree-sitter-" "tree-sitter-")
                                collect (merge-pathnames
                                         (format nil "~A~A.~A" prefix name suffix)
                                         directory)))))

(defun available-languages ()
  "Names of the grammars found in the library search directories."
  (let ((names '()))
    (dolist (directory (search-directories))
      (dolist (file (uiop:directory-files directory))
        (let ((name (pathname-name file))
              (type (pathname-type file)))
          (when (and name type
                     (member type (library-suffixes) :test #'string=)
                     (> (length name) 15)
                     (string= "libtree-sitter-" name :end2 15)
                     ;; Skip versioned copies like libtree-sitter-c.15.dylib.
                     (not (find #\. name)))
            (pushnew (subseq name 15) names :test #'string=)))))
    (sort names #'string<)))

(defun load-language (name &key library symbol)
  "Load the grammar NAME (a string designator such as \"python\" or :python)
and return its LANGUAGE.  The grammar is looked up as libtree-sitter-NAME in
the library search directories unless LIBRARY, a path to a shared library, is
given.  SYMBOL overrides the name of the C entry point (tree_sitter_NAME).
Languages are cached: loading the same name twice returns the same object."
  (let ((name (normalize-language-name name)))
    (with-languages-lock
      (or (and (not library) (gethash name *languages*))
          (let* ((symbol (or symbol
                             (format nil "tree_sitter_~A" (substitute #\_ #\- name))))
                 (path (or library
                           (find-if #'probe-file (grammar-library-candidates name))
                           (error 'language-not-found
                                  :name name
                                  :reason (format nil "no libtree-sitter-~A library in ~{~A~^, ~}"
                                                  name (mapcar #'namestring
                                                               (search-directories)))))))
            (handler-case (cffi:load-foreign-library path)
              (cffi:load-foreign-library-error (e)
                (error 'language-not-found :name name :reason e)))
            (let ((function (cffi:foreign-symbol-pointer symbol)))
              (unless function
                (error 'language-not-found
                       :name name
                       :reason (format nil "~A does not define ~A" path symbol)))
              (let ((language (make-instance
                               'language
                               :name name
                               :pointer (cffi:foreign-funcall-pointer
                                         function () :pointer))))
                (check-language-version language)
                (setf (gethash name *languages*) language))))))))

(defun language-copy (language)
  "Another reference to LANGUAGE, as a new LANGUAGE object.  Grammars loaded
from shared libraries live for the whole session, so this is only needed to
manage the lifetime of languages that the C library reference counts.  The
reference is dropped when the copy is garbage collected."
  (let* ((pointer (ffi:ts-language-copy (language-pointer language)))
         (copy (make-instance 'language :pointer pointer
                                        :name (language-name language))))
    (trivial-garbage:finalize copy (lambda () (ffi:ts-language-delete pointer)))
    copy))

(defun ensure-language (designator)
  "Coerce DESIGNATOR, a LANGUAGE or a language name, to a LANGUAGE."
  (if (typep designator 'language)
      designator
      (load-language designator)))

(defun check-language-version (language)
  (let ((version (language-abi-version language)))
    (unless (<= +min-compatible-language-version+ version +language-version+)
      (error 'language-version-mismatch :name (language-name language)
                                        :abi-version version))
    language))

(defun wrap-language (pointer)
  "The LANGUAGE object for a TSLanguage POINTER handed back by the C library."
  (unless (cffi:null-pointer-p pointer)
    (with-languages-lock
      (or (loop for language being the hash-values of *languages*
                when (cffi:pointer-eq pointer (language-pointer language))
                  return language)
          (make-instance 'language
                         :pointer pointer
                         :name (or (ffi:ts-language-name pointer) "unknown"))))))

(defun language-abi-version (language)
  "The ABI version the grammar was generated for."
  (ffi:ts-language-abi-version (language-pointer language)))

(defun language-version (language)
  "The grammar's semantic version as a list (MAJOR MINOR PATCH), or NIL when
the grammar does not record one (ABI versions before 15)."
  (let ((metadata (ffi:ts-language-metadata (language-pointer language))))
    (unless (cffi:null-pointer-p metadata)
      (cffi:with-foreign-slots ((ffi::major-version ffi::minor-version
                                 ffi::patch-version)
                                metadata (:struct ffi:ts-language-metadata))
        (list ffi::major-version ffi::minor-version ffi::patch-version)))))

(defun language-parseable-p (language)
  "True if LANGUAGE can be given to a parser.  A language taken from a tree
can always be used to inspect that tree, but not always to parse with."
  (ffi:ts-language-is-parseable (language-pointer language)))

(defun language-symbol-count (language)
  "Number of distinct node types in the grammar."
  (ffi:ts-language-symbol-count (language-pointer language)))

(defun language-state-count (language)
  "Number of parse states in the grammar."
  (ffi:ts-language-state-count (language-pointer language)))

(defun language-field-count (language)
  "Number of distinct field names in the grammar."
  (ffi:ts-language-field-count (language-pointer language)))

(defun language-symbol-name (language symbol)
  "The node type name for the numeric SYMBOL, or NIL."
  (ffi:ts-language-symbol-name (language-pointer language) symbol))

(defun language-symbol-id (language name &key (named t))
  "The numeric symbol of the node type NAME, or NIL if there is none.
NAMED selects between named nodes and anonymous (literal token) nodes."
  (with-utf8 (pointer length name)
    (let ((id (ffi:ts-language-symbol-for-name (language-pointer language)
                                               pointer length named)))
      (if (zerop id) nil id))))

(defun language-symbol-type (language symbol)
  "One of :REGULAR, :ANONYMOUS, :SUPERTYPE or :AUXILIARY."
  (ffi:ts-language-symbol-type (language-pointer language) symbol))

(defun language-field-name (language field-id)
  "The field name for the numeric FIELD-ID, or NIL."
  (ffi:ts-language-field-name-for-id (language-pointer language) field-id))

(defun language-field-id (language name)
  "The numeric id of the field NAME, or NIL if the grammar has no such field."
  (with-utf8 (pointer length name)
    (let ((id (ffi:ts-language-field-id-for-name (language-pointer language)
                                                 pointer length)))
      (if (zerop id) nil id))))

(defun symbol-array-list (pointer count)
  (loop for i below count collect (cffi:mem-aref pointer :uint16 i)))

(defun language-supertypes (language)
  "List of the symbols that are supertypes in the grammar."
  (cffi:with-foreign-object (length :uint32)
    (let ((symbols (ffi:ts-language-supertypes (language-pointer language) length)))
      (symbol-array-list symbols (cffi:mem-ref length :uint32)))))

(defun language-subtypes (language supertype)
  "List of the symbols that are subtypes of the symbol SUPERTYPE."
  (cffi:with-foreign-object (length :uint32)
    (let ((symbols (ffi:ts-language-subtypes (language-pointer language)
                                             supertype length)))
      (symbol-array-list symbols (cffi:mem-ref length :uint32)))))
