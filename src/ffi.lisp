;;;; ffi.lisp -- raw bindings for tree_sitter/api.h (tree-sitter 0.25+)
;;;;
;;;; Every C function `ts_foo_bar' bound here is available as
;;;; TREE-SITTER/FFI:TS-FOO-BAR and is exported in package.lisp.
;;;; TSNode, TSPoint and TSTreeCursor are passed and returned by value in the C
;;;; API, so those calls go through libffi (cffi-libffi).

(in-package #:tree-sitter/ffi)

;;; ---------------------------------------------------------------------------
;;; Library loading

(defvar *library-directories*
  (list #p"/opt/homebrew/lib/" #p"/usr/local/lib/" #p"/opt/local/lib/"
        #p"/usr/lib/" #p"/usr/lib64/")
  "Extra directories searched for libtree-sitter and for grammar libraries.
The directories named by the TREE_SITTER_LIBDIR environment variable (colon
separated) are searched first.")

(defun library-directories ()
  "All directories to search for shared libraries, most specific first."
  (let ((env (uiop:getenv "TREE_SITTER_LIBDIR")))
    (remove-if-not
     #'uiop:directory-exists-p
     (append (when (and env (plusp (length env)))
               (mapcar #'uiop:ensure-directory-pathname
                       (uiop:split-string env :separator ":")))
             *library-directories*))))

(cffi:define-foreign-library libtree-sitter
  (:darwin (:or "libtree-sitter.dylib" "libtree-sitter.0.dylib"))
  (:windows (:or "libtree-sitter.dll" "tree-sitter.dll"))
  (:unix (:or "libtree-sitter.so" "libtree-sitter.so.0"))
  (t (:default "libtree-sitter")))

(defun load-libtree-sitter ()
  (unless (cffi:foreign-library-loaded-p 'libtree-sitter)
    (cffi:load-foreign-library 'libtree-sitter
                               :search-path (library-directories))))

(load-libtree-sitter)

;;; ---------------------------------------------------------------------------
;;; Constants and enums

(defconstant +language-version+ 15
  "Latest grammar ABI version this binding was written against.")
(defconstant +min-compatible-language-version+ 13)

(cffi:defcenum input-encoding :utf8 :utf16le :utf16be :custom)
(cffi:defcenum log-type :parse :lex)
(cffi:defcenum symbol-type :regular :anonymous :supertype :auxiliary)
(cffi:defcenum quantifier :zero :zero-or-one :zero-or-more :one :one-or-more)
(cffi:defcenum predicate-step-type :done :capture :string)
(cffi:defcenum query-error
  :none :syntax :node-type :field :capture :structure :language)

;;; ---------------------------------------------------------------------------
;;; Value types: TSPoint, TSRange, TSInputEdit, TSNode

(deftype u32 () '(unsigned-byte 32))

(defstruct (point (:constructor make-point (row column)))
  "A zero based (row, column) position. COLUMN is counted in bytes."
  (row 0 :type u32)
  (column 0 :type u32))

(defmethod make-load-form ((p point) &optional env)
  (make-load-form-saving-slots p :environment env))

(defstruct range
  "A span of source text, both as points and as byte offsets."
  (start-point (make-point 0 0) :type point)
  (end-point (make-point 0 0) :type point)
  (start-byte 0 :type u32)
  (end-byte 0 :type u32))

(defstruct input-edit
  "Description of a source edit, for TS-TREE-EDIT."
  (start-byte 0 :type u32)
  (old-end-byte 0 :type u32)
  (new-end-byte 0 :type u32)
  (start-point (make-point 0 0) :type point)
  (old-end-point (make-point 0 0) :type point)
  (new-end-point (make-point 0 0) :type point))

(defstruct (node (:constructor %make-node (c0 c1 c2 c3 id tree-address))
                 (:copier nil)
                 (:predicate node-p))
  "A syntax node: a by-value copy of the C TSNode, plus the Lisp object that
owns the underlying tree (so that the tree outlives its nodes)."
  (c0 0 :type u32)
  (c1 0 :type u32)
  (c2 0 :type u32)
  (c3 0 :type u32)
  (id 0 :type (unsigned-byte 64))
  (tree-address 0 :type (unsigned-byte 64))
  (owner nil))

(cffi:defcstruct (ts-point :class ts-point-type)
  (row :uint32)
  (column :uint32))

(cffi:defcstruct ts-range
  (start-point (:struct ts-point))
  (end-point (:struct ts-point))
  (start-byte :uint32)
  (end-byte :uint32))

(cffi:defcstruct ts-input-edit
  (start-byte :uint32)
  (old-end-byte :uint32)
  (new-end-byte :uint32)
  (start-point (:struct ts-point))
  (old-end-point (:struct ts-point))
  (new-end-point (:struct ts-point)))

(cffi:defcstruct (ts-node :class ts-node-type)
  (context :uint32 :count 4)
  (id :pointer)
  (tree :pointer))

(cffi:defcstruct (ts-tree-cursor :class ts-tree-cursor-type)
  (tree :pointer)
  (id :pointer)
  (context :uint32 :count 3))

(cffi:defcstruct ts-query-capture
  (node (:struct ts-node))
  (index :uint32))

(cffi:defcstruct ts-query-match
  (id :uint32)
  (pattern-index :uint16)
  (capture-count :uint16)
  (captures :pointer))

(cffi:defcstruct ts-query-predicate-step
  (type :int)
  (value-id :uint32))

;; TSInput, TSParseOptions and TSLogger are passed by value to the parser.  From Lisp
;; they are given as property lists of slot names and values.
(cffi:defcstruct ts-input
  (payload :pointer)
  (read-function :pointer)
  (encoding :int)
  (decode :pointer))

(cffi:defcstruct ts-logger
  (payload :pointer)
  (log-function :pointer))

(cffi:defcstruct ts-parse-options
  (payload :pointer)
  (progress-callback :pointer))

(cffi:defcstruct ts-parse-state
  (payload :pointer)
  (current-byte-offset :uint32)
  (has-error :bool))

(cffi:defcstruct ts-query-cursor-options
  (payload :pointer)
  (progress-callback :pointer))

(cffi:defcstruct ts-query-cursor-state
  (payload :pointer)
  (current-byte-offset :uint32))

(cffi:defcstruct ts-language-metadata
  (major-version :uint8)
  (minor-version :uint8)
  (patch-version :uint8))

(declaim (inline read-point write-point read-node write-node))

(defun read-point (ptr)
  (make-point (cffi:mem-ref ptr :uint32 0) (cffi:mem-ref ptr :uint32 4)))

(defun write-point (point ptr)
  (setf (cffi:mem-ref ptr :uint32 0) (point-row point)
        (cffi:mem-ref ptr :uint32 4) (point-column point))
  ptr)

(defun read-node (ptr)
  (%make-node (cffi:mem-ref ptr :uint32 0)
              (cffi:mem-ref ptr :uint32 4)
              (cffi:mem-ref ptr :uint32 8)
              (cffi:mem-ref ptr :uint32 12)
              (cffi:mem-ref ptr :uint64 16)
              (cffi:mem-ref ptr :uint64 24)))

(defun write-node (node ptr)
  (setf (cffi:mem-ref ptr :uint32 0) (node-c0 node)
        (cffi:mem-ref ptr :uint32 4) (node-c1 node)
        (cffi:mem-ref ptr :uint32 8) (node-c2 node)
        (cffi:mem-ref ptr :uint32 12) (node-c3 node)
        (cffi:mem-ref ptr :uint64 16) (node-id node)
        (cffi:mem-ref ptr :uint64 24) (node-tree-address node))
  ptr)

(defun read-range (ptr)
  (make-range :start-point (read-point ptr)
              :end-point (read-point (cffi:inc-pointer ptr 8))
              :start-byte (cffi:mem-ref ptr :uint32 16)
              :end-byte (cffi:mem-ref ptr :uint32 20)))

(defun write-range (range ptr)
  (write-point (range-start-point range) ptr)
  (write-point (range-end-point range) (cffi:inc-pointer ptr 8))
  (setf (cffi:mem-ref ptr :uint32 16) (range-start-byte range)
        (cffi:mem-ref ptr :uint32 20) (range-end-byte range))
  ptr)

(defun write-input-edit (edit ptr)
  (setf (cffi:mem-ref ptr :uint32 0) (input-edit-start-byte edit)
        (cffi:mem-ref ptr :uint32 4) (input-edit-old-end-byte edit)
        (cffi:mem-ref ptr :uint32 8) (input-edit-new-end-byte edit))
  (write-point (input-edit-start-point edit) (cffi:inc-pointer ptr 12))
  (write-point (input-edit-old-end-point edit) (cffi:inc-pointer ptr 20))
  (write-point (input-edit-new-end-point edit) (cffi:inc-pointer ptr 28))
  ptr)

(defmethod cffi:translate-from-foreign (ptr (type ts-point-type))
  (read-point ptr))

(defmethod cffi:translate-into-foreign-memory ((value point) (type ts-point-type) ptr)
  (write-point value ptr))

(defmethod cffi:translate-from-foreign (ptr (type ts-node-type))
  (read-node ptr))

(defmethod cffi:translate-into-foreign-memory ((value node) (type ts-node-type) ptr)
  (write-node value ptr))

(defmethod cffi:translate-from-foreign (ptr (type ts-tree-cursor-type))
  ;; A TSTreeCursor returned by value is moved to the heap; the caller owns
  ;; the returned pointer (see TS-TREE-CURSOR-DELETE and CFFI:FOREIGN-FREE).
  (let* ((size (cffi:foreign-type-size '(:struct ts-tree-cursor)))
         (copy (cffi:foreign-alloc :uint8 :count size)))
    (dotimes (i size copy)
      (setf (cffi:mem-aref copy :uint8 i) (cffi:mem-aref ptr :uint8 i)))))

;;; ---------------------------------------------------------------------------
;;; Entry points
;;;
;;; CFFI looks a function up with dlsym on every call that goes through
;;; libffi, which costs far more than the call itself.  So the address of each
;;; such function is cached in a cell.  The cells are emptied before an image
;;; is saved, because the library is mapped at another address in the next
;;; process.

(defvar *entry-points* '()
  "List of (C-NAME . ADDRESS-OR-NIL) cells, one for each by-value function.")

(defun entry-point-cell (c-name)
  (or (assoc c-name *entry-points* :test #'string=)
      (first (push (cons c-name nil) *entry-points*))))

(declaim (inline entry-point))
(defun entry-point (cell)
  (or (cdr cell)
      (setf (cdr cell)
            (or (cffi:foreign-symbol-pointer (car cell))
                (error "libtree-sitter does not define ~A" (car cell))))))

(defun clear-entry-points ()
  (dolist (cell *entry-points*)
    (setf (cdr cell) nil)))

(uiop:register-image-dump-hook 'clear-entry-points)
#+sbcl (pushnew 'clear-entry-points sb-ext:*save-hooks*)

;;; ---------------------------------------------------------------------------
;;; DEFTS: define a binding for one C function.
;;;
;;; Type shorthands: NODE, POINT, CURSOR-VALUE, INPUT, PARSE-OPTIONS and
;;; LOGGER are the by-value structs;
;;; :U16, :U32 and :BOOL are small scalars; :STRING is a borrowed const char*.
;;;
;;; libffi stores every integral return value as a full machine word, while
;;; CFFI reads translated return types through a pointer to the result.  So
;;; for calls that involve a by-value struct we declare small scalar results
;;; as :UINT64 and narrow them here.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun by-value-type (type)
    (case type
      (node '(:struct ts-node))
      (point '(:struct ts-point))
      (cursor-value '(:struct ts-tree-cursor))
      (input '(:struct ts-input))
      (parse-options '(:struct ts-parse-options))
      (logger '(:struct ts-logger))))

  (defun plain-type (type)
    (or (by-value-type type)
        (case type (:u16 :uint16) (:u32 :uint32) (t type))))

  (defun lisp-name (c-name &optional (prefix ""))
    (intern (format nil "~A~:@(~A~)" prefix (substitute #\- #\_ c-name))
            '#:tree-sitter/ffi)))

(defmacro defts (c-name return-type &rest args)
  (let* ((name (lisp-name c-name))
         (arg-names (mapcar #'first args))
         (cffi-args (loop for (arg type) in args
                          collect (list arg (plain-type type))))
         (by-value-p (or (by-value-type return-type)
                         (some (lambda (arg) (by-value-type (second arg))) args))))
    (if (not by-value-p)
        `(progn
           (declaim (inline ,name))
           (cffi:defcfun (,c-name ,name) ,(plain-type return-type) ,@cffi-args))
        (let ((raw (lisp-name c-name "%")))
          (multiple-value-bind (raw-type convert)
              (ecase return-type
                ((node point cursor-value :void :pointer :int64)
                 (values (plain-type return-type) 'progn))
                (:bool (values :uint64 '%bool))
                (:u16 (values :uint64 '%u16))
                (:u32 (values :uint64 '%u32))
                (:string (values :pointer '%string)))
            `(progn
               (defun ,raw ,arg-names
                 (cffi:foreign-funcall-pointer
                  (entry-point (load-time-value (entry-point-cell ,c-name)))
                  ()
                  ,@(loop for (arg type) in cffi-args collect type collect arg)
                  ,raw-type))
               (defun ,name ,arg-names (,convert (,raw ,@arg-names)))))))))

(defmacro %bool (form) `(logtest #xff ,form))
(defmacro %u16 (form) `(ldb (byte 16 0) ,form))
(defmacro %u32 (form) `(ldb (byte 32 0) ,form))
(defmacro %string (form)
  `(let ((pointer ,form))
     (if (cffi:null-pointer-p pointer)
         nil
         (cffi:foreign-string-to-lisp pointer :encoding :utf-8))))

(defun free (pointer)
  "Release memory that tree-sitter allocated with malloc."
  (cffi:foreign-funcall "free" :pointer pointer :void))

;;; ---------------------------------------------------------------------------
;;; Parser

(defts "ts_parser_new" :pointer)
(defts "ts_parser_delete" :void (self :pointer))
(defts "ts_parser_language" :pointer (self :pointer))
(defts "ts_parser_set_language" :bool (self :pointer) (language :pointer))
(defts "ts_parser_set_included_ranges" :bool
  (self :pointer) (ranges :pointer) (count :uint32))
(defts "ts_parser_included_ranges" :pointer (self :pointer) (count :pointer))
(defts "ts_parser_parse_string" :pointer
  (self :pointer) (old-tree :pointer) (string :pointer) (length :uint32))
(defts "ts_parser_parse_string_encoding" :pointer
  (self :pointer) (old-tree :pointer) (string :pointer) (length :uint32)
  (encoding input-encoding))
(defts "ts_parser_parse_with_options" :pointer
  (self :pointer) (old-tree :pointer) (input input) (options parse-options))
(defts "ts_parser_reset" :void (self :pointer))
(defts "ts_parser_set_logger" :void (self :pointer) (logger logger))
(defts "ts_parser_print_dot_graphs" :void (self :pointer) (fd :int))

;;; ---------------------------------------------------------------------------
;;; Tree

(defts "ts_tree_copy" :pointer (self :pointer))
(defts "ts_tree_delete" :void (self :pointer))
(defts "ts_tree_root_node" node (self :pointer))
(defts "ts_tree_root_node_with_offset" node
  (self :pointer) (offset-bytes :uint32) (offset-extent point))
(defts "ts_tree_language" :pointer (self :pointer))
(defts "ts_tree_included_ranges" :pointer (self :pointer) (length :pointer))
(defts "ts_tree_edit" :void (self :pointer) (edit :pointer))
(defts "ts_tree_get_changed_ranges" :pointer
  (old-tree :pointer) (new-tree :pointer) (length :pointer))
(defts "ts_tree_print_dot_graph" :void (self :pointer) (fd :int))

;;; ---------------------------------------------------------------------------
;;; Node

(defts "ts_node_type" :string (self node))
(defts "ts_node_symbol" :u16 (self node))
(defts "ts_node_language" :pointer (self node))
(defts "ts_node_grammar_type" :string (self node))
(defts "ts_node_grammar_symbol" :u16 (self node))
(defts "ts_node_start_byte" :u32 (self node))
(defts "ts_node_start_point" point (self node))
(defts "ts_node_end_byte" :u32 (self node))
(defts "ts_node_end_point" point (self node))
(defts "ts_node_string" :pointer (self node))
(defts "ts_node_is_null" :bool (self node))
(defts "ts_node_is_named" :bool (self node))
(defts "ts_node_is_missing" :bool (self node))
(defts "ts_node_is_extra" :bool (self node))
(defts "ts_node_has_changes" :bool (self node))
(defts "ts_node_has_error" :bool (self node))
(defts "ts_node_is_error" :bool (self node))
(defts "ts_node_parse_state" :u16 (self node))
(defts "ts_node_next_parse_state" :u16 (self node))
(defts "ts_node_parent" node (self node))
(defts "ts_node_child_with_descendant" node (self node) (descendant node))
(defts "ts_node_child" node (self node) (child-index :uint32))
(defts "ts_node_field_name_for_child" :string (self node) (child-index :uint32))
(defts "ts_node_field_name_for_named_child" :string
  (self node) (named-child-index :uint32))
(defts "ts_node_child_count" :u32 (self node))
(defts "ts_node_named_child" node (self node) (child-index :uint32))
(defts "ts_node_named_child_count" :u32 (self node))
(defts "ts_node_child_by_field_name" node
  (self node) (name :pointer) (name-length :uint32))
(defts "ts_node_child_by_field_id" node (self node) (field-id :uint16))
(defts "ts_node_next_sibling" node (self node))
(defts "ts_node_prev_sibling" node (self node))
(defts "ts_node_next_named_sibling" node (self node))
(defts "ts_node_prev_named_sibling" node (self node))
(defts "ts_node_first_child_for_byte" node (self node) (byte :uint32))
(defts "ts_node_first_named_child_for_byte" node (self node) (byte :uint32))
(defts "ts_node_descendant_count" :u32 (self node))
(defts "ts_node_descendant_for_byte_range" node
  (self node) (start :uint32) (end :uint32))
(defts "ts_node_descendant_for_point_range" node
  (self node) (start point) (end point))
(defts "ts_node_named_descendant_for_byte_range" node
  (self node) (start :uint32) (end :uint32))
(defts "ts_node_named_descendant_for_point_range" node
  (self node) (start point) (end point))
(defts "ts_node_edit" :void (self :pointer) (edit :pointer))
(defts "ts_node_eq" :bool (self node) (other node))
(defts "ts_point_edit" :void (point :pointer) (point-byte :pointer) (edit :pointer))
(defts "ts_range_edit" :void (range :pointer) (edit :pointer))

;;; ---------------------------------------------------------------------------
;;; Tree cursor.  Cursors are handled as pointers to a heap allocated
;;; TSTreeCursor; TS-TREE-CURSOR-NEW and TS-TREE-CURSOR-COPY return a fresh
;;; allocation that must be released with TS-TREE-CURSOR-DELETE followed by
;;; CFFI:FOREIGN-FREE.

(defts "ts_tree_cursor_new" cursor-value (node node))
(defts "ts_tree_cursor_delete" :void (self :pointer))
(defts "ts_tree_cursor_reset" :void (self :pointer) (node node))
(defts "ts_tree_cursor_reset_to" :void (dst :pointer) (src :pointer))
(defts "ts_tree_cursor_current_node" node (self :pointer))
(defts "ts_tree_cursor_current_field_name" :string (self :pointer))
(defts "ts_tree_cursor_current_field_id" :u16 (self :pointer))
(defts "ts_tree_cursor_goto_parent" :bool (self :pointer))
(defts "ts_tree_cursor_goto_next_sibling" :bool (self :pointer))
(defts "ts_tree_cursor_goto_previous_sibling" :bool (self :pointer))
(defts "ts_tree_cursor_goto_first_child" :bool (self :pointer))
(defts "ts_tree_cursor_goto_last_child" :bool (self :pointer))
(defts "ts_tree_cursor_goto_descendant" :void
  (self :pointer) (goal-descendant-index :uint32))
(defts "ts_tree_cursor_current_descendant_index" :u32 (self :pointer))
(defts "ts_tree_cursor_current_depth" :u32 (self :pointer))
(defts "ts_tree_cursor_goto_first_child_for_byte" :int64
  (self :pointer) (goal-byte :uint32))
(defts "ts_tree_cursor_goto_first_child_for_point" :int64
  (self :pointer) (goal-point point))
(defts "ts_tree_cursor_copy" cursor-value (cursor :pointer))

;;; ---------------------------------------------------------------------------
;;; Query

(defts "ts_query_new" :pointer
  (language :pointer) (source :pointer) (source-len :uint32)
  (error-offset :pointer) (error-type :pointer))
(defts "ts_query_delete" :void (self :pointer))
(defts "ts_query_copy" :pointer (self :pointer))
(defts "ts_query_pattern_count" :u32 (self :pointer))
(defts "ts_query_capture_count" :u32 (self :pointer))
(defts "ts_query_string_count" :u32 (self :pointer))
(defts "ts_query_start_byte_for_pattern" :u32 (self :pointer) (pattern-index :uint32))
(defts "ts_query_end_byte_for_pattern" :u32 (self :pointer) (pattern-index :uint32))
(defts "ts_query_predicates_for_pattern" :pointer
  (self :pointer) (pattern-index :uint32) (step-count :pointer))
(defts "ts_query_is_pattern_rooted" :bool (self :pointer) (pattern-index :uint32))
(defts "ts_query_is_pattern_non_local" :bool (self :pointer) (pattern-index :uint32))
(defts "ts_query_is_pattern_guaranteed_at_step" :bool
  (self :pointer) (byte-offset :uint32))
(defts "ts_query_capture_name_for_id" :pointer
  (self :pointer) (index :uint32) (length :pointer))
(defts "ts_query_capture_quantifier_for_id" quantifier
  (self :pointer) (pattern-index :uint32) (capture-index :uint32))
(defts "ts_query_string_value_for_id" :pointer
  (self :pointer) (index :uint32) (length :pointer))
(defts "ts_query_disable_capture" :void
  (self :pointer) (name :pointer) (length :uint32))
(defts "ts_query_disable_pattern" :void (self :pointer) (pattern-index :uint32))

(defts "ts_query_cursor_new" :pointer)
(defts "ts_query_cursor_delete" :void (self :pointer))
(defts "ts_query_cursor_exec" :void (self :pointer) (query :pointer) (node node))
(defts "ts_query_cursor_exec_with_options" :void
  (self :pointer) (query :pointer) (node node) (query-options :pointer))
(defts "ts_query_cursor_did_exceed_match_limit" :bool (self :pointer))
(defts "ts_query_cursor_match_limit" :u32 (self :pointer))
(defts "ts_query_cursor_set_match_limit" :void (self :pointer) (limit :uint32))
(defts "ts_query_cursor_set_byte_range" :bool
  (self :pointer) (start-byte :uint32) (end-byte :uint32))
(defts "ts_query_cursor_set_point_range" :bool
  (self :pointer) (start-point point) (end-point point))
(defts "ts_query_cursor_set_containing_byte_range" :bool
  (self :pointer) (start-byte :uint32) (end-byte :uint32))
(defts "ts_query_cursor_set_containing_point_range" :bool
  (self :pointer) (start-point point) (end-point point))
(defts "ts_query_cursor_next_match" :bool (self :pointer) (match :pointer))
(defts "ts_query_cursor_remove_match" :void (self :pointer) (match-id :uint32))
(defts "ts_query_cursor_next_capture" :bool
  (self :pointer) (match :pointer) (capture-index :pointer))
(defts "ts_query_cursor_set_max_start_depth" :void
  (self :pointer) (max-start-depth :uint32))

;;; ---------------------------------------------------------------------------
;;; Language

(defts "ts_language_copy" :pointer (self :pointer))
(defts "ts_language_delete" :void (self :pointer))
(defts "ts_language_is_parseable" :bool (self :pointer))
(defts "ts_language_symbol_count" :u32 (self :pointer))
(defts "ts_language_state_count" :u32 (self :pointer))
(defts "ts_language_symbol_for_name" :u16
  (self :pointer) (string :pointer) (length :uint32) (is-named :bool))
(defts "ts_language_field_count" :u32 (self :pointer))
(defts "ts_language_field_name_for_id" :string (self :pointer) (id :uint16))
(defts "ts_language_field_id_for_name" :u16
  (self :pointer) (name :pointer) (name-length :uint32))
(defts "ts_language_supertypes" :pointer (self :pointer) (length :pointer))
(defts "ts_language_subtypes" :pointer
  (self :pointer) (supertype :uint16) (length :pointer))
(defts "ts_language_symbol_name" :string (self :pointer) (symbol :uint16))
(defts "ts_language_symbol_type" symbol-type (self :pointer) (symbol :uint16))
(defts "ts_language_abi_version" :u32 (self :pointer))
(defts "ts_language_metadata" :pointer (self :pointer))
(defts "ts_language_next_state" :u16
  (self :pointer) (state :uint16) (symbol :uint16))
(defts "ts_language_name" :string (self :pointer))

;;; ---------------------------------------------------------------------------
;;; Lookahead iterator

(defts "ts_lookahead_iterator_new" :pointer (self :pointer) (state :uint16))
(defts "ts_lookahead_iterator_delete" :void (self :pointer))
(defts "ts_lookahead_iterator_reset_state" :bool (self :pointer) (state :uint16))
(defts "ts_lookahead_iterator_reset" :bool
  (self :pointer) (language :pointer) (state :uint16))
(defts "ts_lookahead_iterator_language" :pointer (self :pointer))
(defts "ts_lookahead_iterator_next" :bool (self :pointer))
(defts "ts_lookahead_iterator_current_symbol" :u16 (self :pointer))
(defts "ts_lookahead_iterator_current_symbol_name" :string (self :pointer))
