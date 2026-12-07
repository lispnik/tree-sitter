;;;; query.lisp -- pattern matching queries

(in-package #:tree-sitter)

(defclass query (foreign-object)
  ((language :initarg :language :reader query-language)
   (source :initarg :source :reader query-source)
   (capture-names :initarg :capture-names :reader %capture-names
                  :documentation "Vector of capture names, by capture index.")
   (predicates :initarg :predicates :reader %predicates
               :documentation "Vector of predicate lists, by pattern index."))
  (:documentation "A compiled set of S-expression patterns."))

(defmethod destructor ((query query))
  (lambda (pointer) (ffi:ts-query-delete pointer)))

(defmethod print-object ((query query) stream)
  (print-unreadable-object (query stream :type t :identity t)
    (if (%pointer query)
        (format stream "~A, ~D pattern~:P" (language-name (query-language query))
                (query-pattern-count query))
        (write-string "freed" stream))))

(defstruct (capture (:constructor make-capture (name index node)))
  "A node captured by a query, with the capture's NAME (without the @) and
its numeric INDEX within the query."
  (name "" :type string :read-only t)
  (index 0 :type fixnum :read-only t)
  (node nil :read-only t))

(defstruct (query-match (:conc-name match-)
                        (:constructor make-query-match (id pattern-index captures)))
  "One match of a query pattern: the index of the pattern that matched and
the list of CAPTUREs it made."
  (id 0 :type fixnum :read-only t)
  (pattern-index 0 :type fixnum :read-only t)
  (captures '() :type list :read-only t))

(defun match-capture-all (match name)
  "List of the nodes MATCH captured under NAME."
  (loop for capture in (match-captures match)
        when (string= name (capture-name capture))
          collect (capture-node capture)))

(defun match-capture (match name)
  "The first node MATCH captured under NAME, or NIL."
  (let ((capture (find name (match-captures match)
                       :key #'capture-name :test #'string=)))
    (and capture (capture-node capture))))

;;; ---------------------------------------------------------------------------
;;; Construction

(defun counted-string (function pointer index)
  "Call a C accessor that returns a string and stores its length."
  (cffi:with-foreign-object (length :uint32)
    (let ((string (funcall function pointer index length)))
      (cffi:foreign-string-to-lisp string :count (cffi:mem-ref length :uint32)
                                          :encoding :utf-8))))

(defun read-predicates (pointer pattern-index)
  "The predicates of one pattern, as a list of (NAME ARGUMENT...) lists.  An
argument is a string or a list (:CAPTURE NAME)."
  (cffi:with-foreign-object (count :uint32)
    (let ((steps (ffi:ts-query-predicates-for-pattern pointer pattern-index count))
          (size (cffi:foreign-type-size '(:struct ffi:ts-query-predicate-step)))
          (predicates '())
          (current '()))
      (dotimes (i (cffi:mem-ref count :uint32))
        (let* ((step (cffi:inc-pointer steps (* i size)))
               (id (cffi:foreign-slot-value
                    step '(:struct ffi:ts-query-predicate-step) 'ffi::value-id)))
          (ecase (cffi:foreign-enum-keyword
                  'ffi:predicate-step-type
                  (cffi:foreign-slot-value
                   step '(:struct ffi:ts-query-predicate-step) 'ffi::type))
            (:done (push (nreverse current) predicates)
             (setf current '()))
            (:capture
             (push (list :capture
                         (counted-string #'ffi:ts-query-capture-name-for-id pointer id))
                   current))
            (:string
             (push (counted-string #'ffi:ts-query-string-value-for-id pointer id)
                   current)))))
      (nreverse predicates))))

(defun make-query (language source)
  "Compile the query SOURCE, a string of one or more S-expression patterns,
for LANGUAGE (a LANGUAGE or a language name).  Signals QUERY-SYNTAX-ERROR if
SOURCE is not a valid query for the language."
  (let ((language (ensure-language language)))
    (cffi:with-foreign-objects ((error-offset :uint32) (error-type :uint32))
      (let ((pointer (with-utf8 (c-source length source)
                       (ffi:ts-query-new (language-pointer language) c-source length
                                         error-offset error-type))))
        (when (cffi:null-pointer-p pointer)
          (error 'query-syntax-error
                 :kind (cffi:foreign-enum-keyword 'ffi:query-error
                                                  (cffi:mem-ref error-type :uint32))
                 ;; The C library reports a byte offset.
                 :offset (length (babel:octets-to-string
                                  (string-octets source)
                                  :end (min (cffi:mem-ref error-offset :uint32)
                                            (length (string-octets source)))
                                  :encoding :utf-8 :errorp nil))
                 :source source))
        (let ((names (make-array (ffi:ts-query-capture-count pointer)))
              (predicates (make-array (ffi:ts-query-pattern-count pointer))))
          (dotimes (i (length names))
            (setf (aref names i)
                  (counted-string #'ffi:ts-query-capture-name-for-id pointer i)))
          (dotimes (i (length predicates))
            (setf (aref predicates i) (read-predicates pointer i)))
          (make-instance 'query :pointer pointer :language language :source source
                                :capture-names names :predicates predicates))))))

;;; ---------------------------------------------------------------------------
;;; Inspection

(defun query-pattern-count (query)
  "Number of patterns in QUERY."
  (ffi:ts-query-pattern-count (pointer query)))

(defun query-capture-count (query)
  "Number of distinct capture names in QUERY."
  (ffi:ts-query-capture-count (pointer query)))

(defun query-string-count (query)
  "Number of string literals in QUERY."
  (ffi:ts-query-string-count (pointer query)))

(defun query-capture-names (query)
  "List of the capture names of QUERY, in capture index order."
  (coerce (%capture-names query) 'list))

(defun query-capture-name (query index)
  "The name of the capture with numeric INDEX."
  (aref (%capture-names query) index))

(defun query-capture-quantifier (query pattern-index capture-index)
  "How often a capture occurs in a pattern: :ZERO, :ZERO-OR-ONE,
:ZERO-OR-MORE, :ONE or :ONE-OR-MORE."
  (ffi:ts-query-capture-quantifier-for-id (pointer query) pattern-index
                                          capture-index))

(defun query-predicates (query pattern-index)
  "The predicates of the pattern at PATTERN-INDEX, as a list of
(NAME ARGUMENT...) lists.  NAME is a string such as \"eq?\"; an argument is a
string or a list (:CAPTURE NAME)."
  (aref (%predicates query) pattern-index))

(defun query-pattern-start-byte (query pattern-index)
  "Byte offset in the query source at which the pattern starts."
  (ffi:ts-query-start-byte-for-pattern (pointer query) pattern-index))

(defun query-pattern-end-byte (query pattern-index)
  "Byte offset in the query source at which the pattern ends."
  (ffi:ts-query-end-byte-for-pattern (pointer query) pattern-index))

(defun query-pattern-rooted-p (query pattern-index)
  "True if the pattern has a single root node."
  (ffi:ts-query-is-pattern-rooted (pointer query) pattern-index))

(defun query-pattern-non-local-p (query pattern-index)
  "True if the pattern can match across several sibling subtrees."
  (ffi:ts-query-is-pattern-non-local (pointer query) pattern-index))

(defun query-disable-capture (query name)
  "Stop QUERY from reporting the capture NAME.  This cannot be undone."
  (with-utf8 (pointer length name)
    (ffi:ts-query-disable-capture (pointer query) pointer length))
  query)

(defun query-disable-pattern (query pattern-index)
  "Stop QUERY from matching the pattern at PATTERN-INDEX.  This cannot be
undone."
  (ffi:ts-query-disable-pattern (pointer query) pattern-index)
  query)

;;; ---------------------------------------------------------------------------
;;; Predicates
;;;
;;; The C library parses predicates such as (#eq? @a "x") but leaves their
;;; evaluation to the host.  The usual text predicates are implemented here.

(defvar *predicate-handlers* (make-hash-table :test 'equal)
  "Maps a predicate name such as \"eq?\" to a function that decides whether a
match is kept.  The function is called with the QUERY-MATCH followed by the
predicate's arguments, each a string or a list (:CAPTURE NAME).  Predicates
without a handler, such as #set!, accept every match.")

(defmacro define-predicate (name (match &rest lambda-list) &body body)
  "Define the query predicate #NAME.  BODY returns true to keep MATCH."
  `(setf (gethash ,name *predicate-handlers*)
         (lambda (,match ,@lambda-list) ,@body)))

(defun argument-texts (match argument)
  "The texts an argument of a predicate stands for."
  (if (stringp argument)
      (list argument)
      (mapcar #'node-text (match-capture-all match (second argument)))))

(defun compare-texts (quantifier test match capture other)
  "Apply TEST to the texts of CAPTURE and OTHER, for all or some of them."
  (let ((texts (argument-texts match capture)))
    (if (stringp other)
        (funcall quantifier (lambda (text) (funcall test text other)) texts)
        (funcall quantifier test texts (argument-texts match other)))))

(defvar *scanners* (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t))

(defun scanner (regex)
  (or (gethash regex *scanners*)
      (setf (gethash regex *scanners*) (cl-ppcre:create-scanner regex))))

(defun text-matches-p (text regex)
  (and (cl-ppcre:scan (scanner regex) text) t))

(define-predicate "eq?" (match capture other)
  (compare-texts #'every #'string= match capture other))
(define-predicate "not-eq?" (match capture other)
  (compare-texts #'every #'string/= match capture other))
(define-predicate "any-eq?" (match capture other)
  (compare-texts #'some #'string= match capture other))
(define-predicate "any-not-eq?" (match capture other)
  (compare-texts #'some #'string/= match capture other))

(define-predicate "match?" (match capture regex)
  (compare-texts #'every #'text-matches-p match capture regex))
(define-predicate "not-match?" (match capture regex)
  (compare-texts #'every (complement #'text-matches-p) match capture regex))
(define-predicate "any-match?" (match capture regex)
  (compare-texts #'some #'text-matches-p match capture regex))
(define-predicate "any-not-match?" (match capture regex)
  (compare-texts #'some (complement #'text-matches-p) match capture regex))

(define-predicate "any-of?" (match capture &rest strings)
  (every (lambda (text) (member text strings :test #'string=))
         (argument-texts match capture)))
(define-predicate "not-any-of?" (match capture &rest strings)
  (notany (lambda (text) (member text strings :test #'string=))
          (argument-texts match capture)))

(defun match-satisfies-predicates-p (query match)
  (loop for (name . arguments) in (aref (%predicates query)
                                        (match-pattern-index match))
        for handler = (gethash name *predicate-handlers*)
        always (or (null handler)
                   (apply handler match arguments))))

;;; ---------------------------------------------------------------------------
;;; Execution

(defconstant +u32-max+ #xFFFFFFFF)

(defun call-with-query-cursor (function query node
                               &key start-byte end-byte start-point end-point
                                 match-limit max-start-depth)
  (let ((cursor (ffi:ts-query-cursor-new)))
    (unwind-protect
         (progn
           (when (or start-byte end-byte)
             (ffi:ts-query-cursor-set-byte-range
              cursor (or start-byte 0) (or end-byte +u32-max+)))
           (when (or start-point end-point)
             (ffi:ts-query-cursor-set-point-range
              cursor
              (or start-point (make-point 0 0))
              (or end-point (make-point +u32-max+ +u32-max+))))
           (when match-limit
             (ffi:ts-query-cursor-set-match-limit cursor match-limit))
           (when max-start-depth
             (ffi:ts-query-cursor-set-max-start-depth cursor max-start-depth))
           (ffi:ts-query-cursor-exec cursor (pointer query) (live node))
           (funcall function cursor))
      (ffi:ts-query-cursor-delete cursor))))

(defun read-match (c-match query owner)
  (cffi:with-foreign-slots ((ffi::id ffi::pattern-index ffi::capture-count
                             ffi::captures)
                            c-match (:struct ffi:ts-query-match))
    (make-query-match
     ffi::id ffi::pattern-index
     (loop with size = (cffi:foreign-type-size '(:struct ffi:ts-query-capture))
           with names = (%capture-names query)
           for i below ffi::capture-count
           for c-capture = (cffi:inc-pointer ffi::captures (* i size))
           for index = (cffi:mem-ref c-capture :uint32 32)
           collect (make-capture (aref names index) index
                                 (adopt (ffi:read-node c-capture) owner))))))

(defun map-query-matches (function query node &rest options
                          &key (predicates t) &allow-other-keys)
  "Call FUNCTION on each QUERY-MATCH of QUERY within NODE.  See QUERY-MATCHES
for the keyword arguments."
  (let ((owner (ffi:node-owner node))
        (options (copy-list options)))
    (remf options :predicates)
    (apply #'call-with-query-cursor
           (lambda (cursor)
             (cffi:with-foreign-object (c-match '(:struct ffi:ts-query-match))
               (loop while (ffi:ts-query-cursor-next-match cursor c-match)
                     do (let ((match (read-match c-match query owner)))
                          (when (or (not predicates)
                                    (match-satisfies-predicates-p query match))
                            (funcall function match))))))
           query node options))
  (values))

(defun query-matches (query node &rest options
                      &key start-byte end-byte start-point end-point
                        match-limit max-start-depth (predicates t))
  "Run QUERY on NODE and return the list of QUERY-MATCHes, ordered by where
each match starts.

START-BYTE/END-BYTE or START-POINT/END-POINT restrict the search to a part of
the document.  MATCH-LIMIT bounds the number of in-progress matches, and
MAX-START-DEPTH how far below NODE a match may begin.  Text predicates such as
#eq? and #match? are applied unless PREDICATES is false."
  (declare (ignore start-byte end-byte start-point end-point match-limit
                   max-start-depth predicates))
  (let ((matches '()))
    (apply #'map-query-matches (lambda (match) (push match matches))
           query node options)
    (nreverse matches)))

(defmacro do-query-matches ((match query node &rest options) &body body)
  "Run BODY with MATCH bound to each match of QUERY within NODE.  OPTIONS are
the keyword arguments of QUERY-MATCHES."
  `(block nil
     (map-query-matches (lambda (,match)
                          (declare (ignorable ,match))
                          ,@body)
                        ,query ,node ,@options)))

(defun query-captures (query node &rest options
                       &key start-byte end-byte start-point end-point
                         match-limit max-start-depth (predicates t))
  "Run QUERY on NODE and return the list of CAPTUREs in document order,
regardless of which pattern made them.  This is the order wanted for uses
like syntax highlighting.  The keyword arguments are those of QUERY-MATCHES."
  (declare (ignore start-byte end-byte start-point end-point match-limit
                   max-start-depth))
  (let ((owner (ffi:node-owner node))
        (captures '())
        (options (copy-list options)))
    (remf options :predicates)
    (apply #'call-with-query-cursor
           (lambda (cursor)
             (cffi:with-foreign-objects ((c-match '(:struct ffi:ts-query-match))
                                         (capture-index :uint32))
               (loop while (ffi:ts-query-cursor-next-capture cursor c-match
                                                             capture-index)
                     do (let ((match (read-match c-match query owner)))
                          (when (or (not predicates)
                                    (match-satisfies-predicates-p query match))
                            (push (nth (cffi:mem-ref capture-index :uint32)
                                       (match-captures match))
                                  captures))))))
           query node options)
    (nreverse captures)))
