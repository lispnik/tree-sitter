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

(defun query-copy (query)
  "An independent copy of QUERY.  Disabling a capture or pattern in one does
not affect the other."
  (make-instance 'query :pointer (ffi:ts-query-copy (pointer query))
                        :language (query-language query)
                        :source (query-source query)
                        :capture-names (%capture-names query)
                        :predicates (%predicates query)))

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

(defstruct (query-property (:conc-name property-)
                           (:constructor make-query-property
                               (key value capture negated)))
  "A property named in a query by #set!, #is? or #is-not?: its KEY, its VALUE
if one was given, and the name of the CAPTURE it was attached to, if any.
NEGATED is true for a property that #is-not? says must not hold."
  (key "" :type string :read-only t)
  (value nil :type (or null string) :read-only t)
  (capture nil :type (or null string) :read-only t)
  (negated nil :read-only t))

(defun parse-property (query pattern-index predicate negated)
  "The QUERY-PROPERTY that PREDICATE, a (NAME ARGUMENT...) list, describes."
  (destructuring-bind (name &rest arguments) predicate
    (let ((strings (remove-if-not #'stringp arguments))
          (captures (remove-if #'stringp arguments)))
      (unless (and (<= 1 (length strings) 2) (<= (length captures) 1))
        (error 'query-syntax-error
               :kind :predicate
               :detail (format nil "#~A takes a key, an optional value and an ~
                                    optional capture" name)
               :offset (length (babel:octets-to-string
                                (string-octets (query-source query))
                                :end (query-pattern-start-byte query pattern-index)
                                :encoding :utf-8))
               :source (query-source query)))
      (make-query-property (first strings) (second strings)
                           (second (first captures)) negated))))

(defun query-property-settings (query pattern-index)
  "The properties that the pattern at PATTERN-INDEX sets with #set!, as a list
of QUERY-PROPERTY objects.  For example (#set! injection.language \"html\")
gives a property with the key \"injection.language\" and the value \"html\".

Tree-sitter gives these no meaning of its own: they are how a query passes
information about a pattern to the program that runs it."
  (loop for predicate in (query-predicates query pattern-index)
        when (string= "set!" (first predicate))
          collect (parse-property query pattern-index predicate nil)))

(defun query-property-predicates (query pattern-index)
  "The properties that the pattern at PATTERN-INDEX tests with #is? and
#is-not?, as a list of QUERY-PROPERTY objects.  PROPERTY-NEGATED is true for
those from #is-not?.

These are assertions about the nodes a pattern captures, such as
(#is-not? local) in highlighting queries.  When a query is run they are
applied for the properties that have a meaning: \"local\", once *LOCALS* is
bound, and any defined with DEFINE-PROPERTY.  The rest are ignored."
  (loop for predicate in (query-predicates query pattern-index)
        for name = (first predicate)
        when (or (string= "is?" name) (string= "is-not?" name))
          collect (parse-property query pattern-index predicate
                                  (string= "is-not?" name))))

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

(defun query-pattern-guaranteed-at-step-p (query byte-offset)
  "True if, once matching has reached the step at BYTE-OFFSET of the query
source, the rest of that pattern is certain to match.  Tools use this to
report a match before it is complete."
  (ffi:ts-query-is-pattern-guaranteed-at-step (pointer query) byte-offset))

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

(define-lock *handlers-lock* "tree-sitter query handlers")

(defun find-handler (name table)
  (with-lock (*handlers-lock*)
    (values (gethash name table))))

(defun (setf find-handler) (function name table)
  (with-lock (*handlers-lock*)
    (setf (gethash name table) function)))

(defmacro define-predicate (name (match &rest lambda-list) &body body)
  "Define the query predicate #NAME.  BODY returns true to keep MATCH."
  `(setf (find-handler ,name *predicate-handlers*)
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

(defvar *scanners* (make-hash-table :test 'equal))

(define-lock *scanners-lock* "tree-sitter scanners")

(defun scanner (regex)
  (with-lock (*scanners-lock*)
    (or (gethash regex *scanners*)
        (setf (gethash regex *scanners*) (cl-ppcre:create-scanner regex)))))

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

;;; Predicates that the queries written for Neovim use.

(defun lua-pattern-regex (pattern)
  "A regular expression that matches what the Lua PATTERN matches, as a
string, or NIL if the pattern uses %b or %f or a class that has no like."
  (let ((length (length pattern))
        (i 0))
    (flet ((quoted (char)
             (if (or (alphanumericp char) (char= char #\Space))
                 (string char)
                 (format nil "\\~C" char)))
           (class-body (char)
             (case (char-downcase char)
               (#\a "A-Za-z") (#\d "0-9") (#\l "a-z") (#\u "A-Z")
               (#\s " \\t\\n\\r\\f\\x0B") (#\w "A-Za-z0-9")
               (#\x "A-Fa-f0-9") (#\p "!-\\/:-@\\[-`{-~")
               (#\c "\\x00-\\x1F\\x7F"))))
      (catch 'unsupported
        (with-output-to-string (out)
          (write-string "(?s)" out)
          (loop while (< i length)
                do (let ((char (char pattern i)))
                     (incf i)
                     (case char
                       (#\^ (write-string (if (= i 1) "^" "\\^") out))
                       (#\$ (write-string (if (= i length) "\\z" "\\$") out))
                       (#\- (write-string "*?" out))
                       ((#\* #\+ #\? #\. #\( #\)) (write-char char out))
                       (#\%
                        (when (>= i length) (throw 'unsupported nil))
                        (let* ((next (char pattern i))
                               (body (class-body next)))
                          (incf i)
                          (cond ((member next '(#\b #\f)) (throw 'unsupported nil))
                                ((digit-char-p next) (format out "\\~C" next))
                                ((and body (alpha-char-p next))
                                 (format out "[~:[~;^~]~A]" (upper-case-p next) body))
                                (t (write-string (quoted next) out)))))
                       (#\[
                        (write-char #\[ out)
                        (when (and (< i length) (char= #\^ (char pattern i)))
                          (write-char #\^ out)
                          (incf i))
                        (loop with first = t
                              do (when (>= i length) (throw 'unsupported nil))
                                 (let ((member (char pattern i)))
                                   (incf i)
                                   (cond ((and (char= member #\]) (not first))
                                          (return))
                                         ((char= member #\%)
                                          (when (>= i length) (throw 'unsupported nil))
                                          (let* ((next (char pattern i))
                                                 (body (class-body next)))
                                            (incf i)
                                            (cond ((and body (alpha-char-p next)
                                                        (upper-case-p next))
                                                   (case next
                                                     (#\S (write-string "\\S" out))
                                                     (#\D (write-string "\\D" out))
                                                     (t (throw 'unsupported nil))))
                                                  ((and body (alpha-char-p next))
                                                   (write-string body out))
                                                  (t (write-string (quoted next) out)))))
                                         ((and (char= member #\-) (not first)
                                               (< i length)
                                               (char/= #\] (char pattern i)))
                                          (write-char #\- out))
                                         (t (write-string (quoted member) out))))
                                 (setf first nil))
                        (write-char #\] out))
                       (t (write-string (quoted char) out))))))))))

(defvar *lua-patterns* (make-hash-table :test 'equal))

(defun text-matches-lua-pattern-p (text pattern)
  "True if the Lua PATTERN is found in TEXT, and also if the pattern is one
this library cannot read."
  (let ((regex (with-lock (*scanners-lock*)
                 (multiple-value-bind (known foundp) (gethash pattern *lua-patterns*)
                   (if foundp
                       known
                       (setf (gethash pattern *lua-patterns*)
                             (ignore-errors (lua-pattern-regex pattern))))))))
    (or (null regex)
        (text-matches-p text regex))))

(define-predicate "lua-match?" (match capture pattern)
  (compare-texts #'every #'text-matches-lua-pattern-p match capture pattern))
(define-predicate "not-lua-match?" (match capture pattern)
  (compare-texts #'every (complement #'text-matches-lua-pattern-p)
                 match capture pattern))

(define-predicate "contains?" (match capture &rest strings)
  (every (lambda (text) (some (lambda (string) (search string text)) strings))
         (argument-texts match capture)))

(defun captured-nodes (match argument)
  (and (consp argument) (match-capture-all match (second argument))))

(defun has-ancestor-p (node types)
  (loop for ancestor = (node-parent node) then (node-parent ancestor)
        while ancestor
        thereis (member (node-type ancestor) types :test #'string=)))

(defun has-parent-p (node types)
  (let ((parent (node-parent node)))
    (and parent (member (node-type parent) types :test #'string=) t)))

(define-predicate "has-ancestor?" (match capture &rest types)
  (every (lambda (node) (has-ancestor-p node types)) (captured-nodes match capture)))
(define-predicate "not-has-ancestor?" (match capture &rest types)
  (notany (lambda (node) (has-ancestor-p node types)) (captured-nodes match capture)))
(define-predicate "has-parent?" (match capture &rest types)
  (every (lambda (node) (has-parent-p node types)) (captured-nodes match capture)))
(define-predicate "not-has-parent?" (match capture &rest types)
  (notany (lambda (node) (has-parent-p node types)) (captured-nodes match capture)))

;;; Property assertions: (#is? key value) and (#is-not? key value).
;;;
;;; Whether a property holds is decided per captured node by a handler for the
;;; property's key.  The one such property this library knows is "local"; see
;;; locals.lisp.

(defvar *property-handlers* (make-hash-table :test 'equal)
  "Maps a property key such as \"local\" to a function that decides whether
the property holds for a node.  The function is called with the node and the
QUERY-PROPERTY, and returns true, false, or :UNKNOWN if it cannot tell.")

(defmacro define-property (key (node property) &body body)
  "Give the query property KEY a meaning for #is? and #is-not?.  BODY is run
with NODE bound to a captured node and PROPERTY to the QUERY-PROPERTY being
tested.  It returns true if the property holds for the node, false if it does
not, and :UNKNOWN if that cannot be decided, in which case the assertion is
ignored."
  `(setf (find-handler ,key *property-handlers*)
         (lambda (,node ,property)
           (declare (ignorable ,node ,property))
           ,@body)))

(defun property-assertion-holds-p (match arguments negated)
  "Decide an #is? or #is-not? predicate with ARGUMENTS for MATCH.  #is? wants
the property to hold for every node concerned, #is-not? for none of them.
The nodes are those of the capture named in the predicate, or else all the
nodes MATCH captured."
  (let* ((strings (remove-if-not #'stringp arguments))
         (capture (second (find-if #'consp arguments)))
         (handler (and strings (find-handler (first strings) *property-handlers*))))
    (or (null handler)
        (let ((property (make-query-property (first strings) (second strings)
                                             capture negated)))
          (loop for node in (if capture
                                (match-capture-all match capture)
                                (mapcar #'capture-node (match-captures match)))
                for holds = (funcall handler node property)
                always (or (eq holds :unknown)
                           (if negated (not holds) holds)))))))

(define-predicate "is?" (match &rest arguments)
  (property-assertion-holds-p match arguments nil))
(define-predicate "is-not?" (match &rest arguments)
  (property-assertion-holds-p match arguments t))

(defun match-satisfies-predicates-p (query match)
  (loop for (name . arguments) in (aref (%predicates query)
                                        (match-pattern-index match))
        for handler = (find-handler name *predicate-handlers*)
        always (or (null handler)
                   (apply handler match arguments))))

;;; ---------------------------------------------------------------------------
;;; Query cursors
;;;
;;; A query cursor runs a query and hands out its results one at a time.
;;; QUERY-MATCHES and QUERY-CAPTURES below are built on it and are what most
;;; callers want; use a cursor directly to stop early, to reuse the cursor's
;;; memory across many queries, or to steer the search with
;;; QUERY-CURSOR-REMOVE-MATCH.

(defconstant +u32-max+ #xFFFFFFFF)

(defstruct (query-progress (:conc-name progress-))
  (function nil)
  (cancelled nil)
  (condition nil))                      ; error raised inside the callback

(defvar *query-progress* nil
  "The QUERY-PROGRESS of the query cursor being advanced on this thread.")

(cffi:defcallback query-progress :bool ((state :pointer))
  (let ((progress *query-progress*))
    (and progress
         ;; An error must not unwind through the C library, so it is kept and
         ;; signalled again once the cursor has returned.
         (handler-case
             (when (funcall (the function (progress-function progress))
                            (cffi:foreign-slot-value
                             state '(:struct ffi:ts-query-cursor-state)
                             'ffi::current-byte-offset))
               (setf (progress-cancelled progress) t))
           (error (condition)
             (setf (progress-condition progress) condition)
             t)))))

(defclass query-cursor (foreign-object)
  ((options :initform (cffi:foreign-alloc '(:struct ffi:ts-query-cursor-options))
            :reader %cursor-options
            :documentation "C options block; must outlive a running query.")
   (query :initform nil :reader query-cursor-query
          :documentation "The QUERY being run, or NIL before the first one.")
   (owner :initform nil :accessor %cursor-owner
          :documentation "The tree being searched.")
   (progress :initform nil :accessor %cursor-progress))
  (:documentation "Runs queries and iterates over their matches.  A cursor
can be reused for any number of queries, one after another."))

(defmethod destructor ((cursor query-cursor))
  (let ((options (%cursor-options cursor)))
    (lambda (pointer)
      (ffi:ts-query-cursor-delete pointer)
      (cffi:foreign-free options))))

(defun make-query-cursor ()
  "A new query cursor.  Start a query on it with QUERY-CURSOR-EXEC."
  (make-instance 'query-cursor :pointer (ffi:ts-query-cursor-new)))

(defun query-cursor-match-limit (cursor)
  "The most in-progress matches CURSOR keeps at once.  By default there is no
limit, which is reported as the largest 32 bit integer."
  (ffi:ts-query-cursor-match-limit (pointer cursor)))

(defun (setf query-cursor-match-limit) (limit cursor)
  "Bound the number of in-progress matches of CURSOR.  When the bound is hit
the earliest match is dropped; see QUERY-CURSOR-EXCEEDED-MATCH-LIMIT-P."
  (ffi:ts-query-cursor-set-match-limit (pointer cursor) limit)
  limit)

(defun query-cursor-exceeded-match-limit-p (cursor)
  "True if CURSOR has dropped matches of the current query because it ran
into its match limit, so that the results are incomplete."
  (ffi:ts-query-cursor-did-exceed-match-limit (pointer cursor)))

(defun query-cursor-cancelled-p (cursor)
  "True if the progress function of the current query cancelled it."
  (let ((progress (%cursor-progress cursor)))
    (and progress (progress-cancelled progress))))

(defun query-cursor-exec (cursor query node
                          &key start-byte end-byte start-point end-point
                            containing-start-byte containing-end-byte
                            containing-start-point containing-end-point
                            match-limit max-start-depth progress)
  "Start running QUERY on NODE with CURSOR, abandoning any query it was
running.  Fetch the results with QUERY-CURSOR-NEXT-MATCH or
QUERY-CURSOR-NEXT-CAPTURE.  Returns CURSOR.

START-BYTE/END-BYTE or START-POINT/END-POINT restrict the search to a part of
the document: a match is reported if any of it lies in that range.
CONTAINING-START-BYTE/CONTAINING-END-BYTE or CONTAINING-START-POINT/
CONTAINING-END-POINT are stricter: a match is reported only if all of its
nodes lie wholly inside that range.  The two kinds can be combined, for
example to find the matches that touch one line but do not reach outside the
screenful around it.

MATCH-LIMIT bounds the number of in-progress matches and MAX-START-DEPTH how
far below NODE a match may begin; without them the cursor's earlier settings
stay in force.

PROGRESS, if given, is a function that is called every so often with the byte
offset the search has reached.  If it returns true the query is cancelled:
no further results are produced and QUERY-CURSOR-CANCELLED-P becomes true."
  (let ((pointer (pointer cursor))
        (options (%cursor-options cursor)))
    ;; Ranges are reset on every run so that a reused cursor does not inherit
    ;; them from the previous query.
    (ffi:ts-query-cursor-set-byte-range pointer
                                        (or start-byte 0) (or end-byte +u32-max+))
    (ffi:ts-query-cursor-set-point-range
     pointer
     (or start-point (make-point 0 0))
     (or end-point (make-point +u32-max+ +u32-max+)))
    ;; An end of zero means that the containing range is unbounded.
    (ffi:ts-query-cursor-set-containing-byte-range
     pointer (or containing-start-byte 0) (or containing-end-byte 0))
    (ffi:ts-query-cursor-set-containing-point-range
     pointer
     (or containing-start-point (make-point 0 0))
     (or containing-end-point (make-point 0 0)))
    (when match-limit
      (ffi:ts-query-cursor-set-match-limit pointer match-limit))
    (when max-start-depth
      (ffi:ts-query-cursor-set-max-start-depth pointer max-start-depth))
    (setf (slot-value cursor 'query) query
          (%cursor-owner cursor) (ffi:node-owner node)
          (%cursor-progress cursor)
          (and progress (make-query-progress :function (as-function progress))))
    (cond (progress
           (setf (cffi:foreign-slot-value
                  options '(:struct ffi:ts-query-cursor-options) 'ffi::payload)
                 (cffi:null-pointer)
                 (cffi:foreign-slot-value
                  options '(:struct ffi:ts-query-cursor-options)
                  'ffi::progress-callback)
                 (cffi:callback query-progress))
           (ffi:ts-query-cursor-exec-with-options pointer (pointer query)
                                                  (live node) options))
          (t
           (ffi:ts-query-cursor-exec pointer (pointer query) (live node))))
    cursor))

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

(defun advance-cursor (cursor advance)
  "Call ADVANCE, a function that steps the C cursor, with the cursor's
progress function in effect.  Returns what ADVANCE returns."
  (let ((query (or (query-cursor-query cursor)
                   (error "~S is not running a query; call QUERY-CURSOR-EXEC first."
                          cursor)))
        (*query-progress* (%cursor-progress cursor)))
    (pointer query)                     ; the query must not have been freed
    (pointer (%cursor-owner cursor))    ; nor the tree
    (prog1 (funcall advance)
      (let ((condition (and *query-progress*
                            (progress-condition *query-progress*))))
        (when condition
          (setf (progress-condition *query-progress*) nil)
          (error condition))))))

(defun query-cursor-next-match (cursor &key (predicates t))
  "The next QUERY-MATCH of the query CURSOR is running, or NIL when there are
no more.  Matches that fail the query's text predicates are skipped unless
PREDICATES is false."
  (let ((query (query-cursor-query cursor))
        (pointer (pointer cursor)))
    (cffi:with-foreign-object (c-match '(:struct ffi:ts-query-match))
      (loop
        (unless (advance-cursor
                 cursor
                 (lambda () (ffi:ts-query-cursor-next-match pointer c-match)))
          (return nil))
        (let ((match (read-match c-match query (%cursor-owner cursor))))
          (when (or (not predicates)
                    (match-satisfies-predicates-p query match))
            (return match)))))))

(defun query-cursor-next-capture (cursor &key (predicates t))
  "The next CAPTURE of the query CURSOR is running, in document order, or NIL
when there are no more.  The second value is the QUERY-MATCH the capture
belongs to, which may still be incomplete.  Captures of matches that fail the
query's text predicates are skipped unless PREDICATES is false."
  (let ((query (query-cursor-query cursor))
        (pointer (pointer cursor)))
    (cffi:with-foreign-objects ((c-match '(:struct ffi:ts-query-match))
                                (capture-index :uint32))
      (loop
        (unless (advance-cursor
                 cursor
                 (lambda ()
                   (ffi:ts-query-cursor-next-capture pointer c-match
                                                     capture-index)))
          (return nil))
        (let ((match (read-match c-match query (%cursor-owner cursor))))
          (when (or (not predicates)
                    (match-satisfies-predicates-p query match))
            (return (values (nth (cffi:mem-ref capture-index :uint32)
                                 (match-captures match))
                            match))))))))

(defun query-cursor-remove-match (cursor match)
  "Tell CURSOR to produce no more captures for MATCH, a QUERY-MATCH or a match
id.  This is for use with QUERY-CURSOR-NEXT-CAPTURE, when a match has been
rejected before all of its captures were seen."
  (ffi:ts-query-cursor-remove-match (pointer cursor)
                                    (if (query-match-p match)
                                        (match-id match)
                                        match))
  cursor)

;;; ---------------------------------------------------------------------------
;;; Running a query in one go

(defun query-run-status (cursor)
  "The values that tell a caller whether its results are complete."
  (values (query-cursor-cancelled-p cursor)
          (query-cursor-exceeded-match-limit-p cursor)))

(defun map-query-matches (function query node &rest options
                          &key (predicates t) &allow-other-keys)
  "Call FUNCTION on each QUERY-MATCH of QUERY within NODE.  See QUERY-MATCHES
for the keyword arguments.  Returns two values: true if the query was
cancelled, and true if it ran into its match limit."
  (let ((options (copy-list options)))
    (remf options :predicates)
    (with-freeing ((cursor (make-query-cursor)))
      (apply #'query-cursor-exec cursor query node options)
      (loop for match = (query-cursor-next-match cursor :predicates predicates)
            while match
            do (funcall function match))
      (query-run-status cursor))))

(defun query-matches (query node &rest options
                      &key start-byte end-byte start-point end-point
                        containing-start-byte containing-end-byte
                        containing-start-point containing-end-point
                        match-limit max-start-depth (predicates t) progress)
  "Run QUERY on NODE and return the list of QUERY-MATCHes, ordered by where
each match starts.

START-BYTE/END-BYTE or START-POINT/END-POINT restrict the search to a part of
the document: a match is reported if any of it lies in that range.  The
CONTAINING- versions of those four arguments report a match only if all of
its nodes lie wholly inside the range.  MATCH-LIMIT bounds the number of
in-progress matches, and MAX-START-DEPTH how far below NODE a match may
begin.  Text predicates such as #eq? and #match? are applied unless
PREDICATES is false.

PROGRESS, if given, is a function that is called every so often with the byte
offset the search has reached.  If it returns true the query is cancelled.

Two more values say whether the list is complete: the second is true if the
query was cancelled, and the third is true if matches were dropped because
MATCH-LIMIT was reached."
  (declare (ignore start-byte end-byte start-point end-point
                   containing-start-byte containing-end-byte
                   containing-start-point containing-end-point
                   match-limit max-start-depth predicates progress))
  (let ((matches '()))
    (multiple-value-bind (cancelled exceeded)
        (apply #'map-query-matches (lambda (match) (push match matches))
               query node options)
      (values (nreverse matches) cancelled exceeded))))

(defmacro do-query-matches ((match query node &rest options) &body body)
  "Run BODY with MATCH bound to each match of QUERY within NODE.  OPTIONS are
the keyword arguments of QUERY-MATCHES.  Returns true if the query was
cancelled by its :PROGRESS function, and as a second value true if it ran
into its match limit."
  `(block nil
     (map-query-matches (lambda (,match)
                          (declare (ignorable ,match))
                          ,@body)
                        ,query ,node ,@options)))

(defun query-captures (query node &rest options
                       &key start-byte end-byte start-point end-point
                         containing-start-byte containing-end-byte
                         containing-start-point containing-end-point
                         match-limit max-start-depth (predicates t) progress)
  "Run QUERY on NODE and return the list of CAPTUREs in document order,
regardless of which pattern made them.  This is the order wanted for uses
like syntax highlighting.  The keyword arguments and the second and third
values are those of QUERY-MATCHES."
  (declare (ignore start-byte end-byte start-point end-point
                   containing-start-byte containing-end-byte
                   containing-start-point containing-end-point
                   match-limit max-start-depth progress))
  (let ((options (copy-list options)))
    (remf options :predicates)
    (with-freeing ((cursor (make-query-cursor)))
      (apply #'query-cursor-exec cursor query node options)
      (let ((captures (loop for capture = (query-cursor-next-capture
                                           cursor :predicates predicates)
                            while capture
                            collect capture)))
        (multiple-value-bind (cancelled exceeded) (query-run-status cursor)
          (values captures cancelled exceeded))))))
