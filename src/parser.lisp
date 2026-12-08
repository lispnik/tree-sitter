;;;; parser.lisp -- parsers

(in-package #:tree-sitter)

;;; Loggers.  The C parser is given its own address as the logger payload,
;;; which the callback uses to find the Lisp function to call.

(defstruct (logger (:conc-name logger-))
  (function nil)
  (condition nil))                      ; error raised by FUNCTION

(defvar *loggers* (make-hash-table)
  "Maps the address of a C parser to its LOGGER.")

(define-lock *loggers-lock* "tree-sitter loggers")

(defun find-logger (pointer)
  (with-lock (*loggers-lock*)
    (values (gethash (cffi:pointer-address pointer) *loggers*))))

(defun (setf find-logger) (logger pointer)
  (with-lock (*loggers-lock*)
    (if logger
        (setf (gethash (cffi:pointer-address pointer) *loggers*) logger)
        (remhash (cffi:pointer-address pointer) *loggers*)))
  logger)

(cffi:defcallback log-message :void
    ((payload :pointer) (type :int) (message :pointer))
  #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((logger (find-logger payload)))
    (when (and logger (not (logger-condition logger)))
      ;; An error must not unwind through the C parser, so it is kept and
      ;; signalled once the parse is over.
      (handler-case
          (funcall (the function (logger-function logger))
                   (cffi:foreign-enum-keyword 'ffi:log-type type)
                   (cffi:foreign-string-to-lisp message :encoding :utf-8))
        (error (condition)
          (setf (logger-condition logger) condition))))))

(defclass parser (foreign-object)
  ((language :initform nil :reader parser-language
             :documentation "The LANGUAGE the parser is set up for, or NIL."))
  (:documentation "A parser. A parser must not be used from two threads at once."))

(defmethod destructor ((parser parser))
  (lambda (pointer)
    (setf (find-logger pointer) nil)
    (ffi:ts-parser-delete pointer)))

(defmethod print-object ((parser parser) stream)
  (print-unreadable-object (parser stream :type t :identity t)
    (format stream "~:[no language~;~:*~A~]"
            (and (parser-language parser)
                 (language-name (parser-language parser))))))

(defun make-parser (&optional language)
  "Create a parser, optionally for LANGUAGE (a LANGUAGE or a language name)."
  (let ((parser (make-instance 'parser :pointer (ffi:ts-parser-new))))
    (when language
      (setf (parser-language parser) language))
    parser))

(defun (setf parser-language) (language parser)
  "Set the language of PARSER to LANGUAGE (a LANGUAGE or a language name)."
  (let ((language (ensure-language language)))
    (unless (ffi:ts-parser-set-language (pointer parser)
                                        (language-pointer language))
      (error 'language-version-mismatch
             :name (language-name language)
             :abi-version (language-abi-version language)))
    (setf (slot-value parser 'language) language)))

(defun parser-logger (parser)
  "The function PARSER reports its work to, or NIL."
  (let ((logger (find-logger (pointer parser))))
    (and logger (logger-function logger))))

(defun (setf parser-logger) (function parser)
  "Make PARSER report what it does to FUNCTION, or stop it doing so if
FUNCTION is NIL.  FUNCTION is called with :PARSE or :LEX, saying which part
of the parser is speaking, and a message string.  This is a debugging aid: a
parse produces a great many messages and runs much slower.

An error signalled by FUNCTION silences it for the rest of the parse and is
signalled again when the parse ends.  FUNCTION must not exit non-locally in
any other way, such as with THROW."
  (let ((pointer (pointer parser)))
    (cond (function
           (setf (find-logger pointer)
                 (make-logger :function (as-function function)))
           (ffi:ts-parser-set-logger
            pointer (list 'ffi::payload pointer
                          'ffi::log-function (cffi:callback log-message))))
          (t
           (ffi:ts-parser-set-logger
            pointer (list 'ffi::payload (cffi:null-pointer)
                          'ffi::log-function (cffi:null-pointer)))
           (setf (find-logger pointer) nil))))
  function)

(defun take-logger-error (parser)
  "The error PARSER's logger function raised during the last parse, if any,
which is forgotten."
  (let ((logger (find-logger (pointer parser))))
    (when logger
      (shiftf (logger-condition logger) nil))))

(defun parser-reset (parser)
  "Make PARSER forget the state of an interrupted parse."
  (ffi:ts-parser-reset (pointer parser))
  parser)

(defun parser-print-dot-graphs (parser pathname)
  "Make PARSER append a drawing of its stack and of each finished tree, in
the DOT language of Graphviz, to the file PATHNAME during every parse.  This
is a debugging aid: the output is large and slows parsing down a great deal.
NIL for PATHNAME turns it off again.  Returns PATHNAME."
  (if pathname
      (call-with-file-descriptor
       (lambda (fd)
         ;; The parser closes the descriptor it is given, so it gets its own.
         (ffi:ts-parser-print-dot-graphs
          (pointer parser) (cffi:foreign-funcall "dup" :int fd :int)))
       pathname "a")
      (ffi:ts-parser-print-dot-graphs (pointer parser) -1))
  pathname)

(defun parser-included-ranges (parser)
  "List of the RANGEs of the document that PARSER will parse."
  (cffi:with-foreign-object (count :uint32)
    (let ((ranges (ffi:ts-parser-included-ranges (pointer parser) count)))
      (range-array-list ranges (cffi:mem-ref count :uint32)))))

(defun (setf parser-included-ranges) (ranges parser)
  "Restrict PARSER to the given list of RANGEs, which must be in ascending
order and must not overlap.  NIL makes it parse whole documents again.  This
is how one language embedded in another is parsed."
  (let* ((count (length ranges))
         (size (cffi:foreign-type-size '(:struct ffi:ts-range))))
    (cffi:with-foreign-object (array :uint8 (max 1 (* count size)))
      (loop for range in ranges
            for i from 0
            do (ffi:write-range range (cffi:inc-pointer array (* i size))))
      (unless (ffi:ts-parser-set-included-ranges (pointer parser) array count)
        (error "Included ranges must be sorted and must not overlap: ~S" ranges))))
  ranges)

(defun call-with-parser (function designator)
  "Call FUNCTION with a parser for DESIGNATOR: a PARSER, used as it is, or a
LANGUAGE or language name, for which a temporary parser is made."
  (if (typep designator 'parser)
      (funcall function designator)
      (with-freeing ((parser (make-parser designator)))
        (funcall function parser))))

;;; ---------------------------------------------------------------------------
;;; Callback driven parsing
;;;
;;; The C parser pulls its input through a read callback and reports progress
;;; through another.  Both run on the thread that called the parser, so the
;;; state they need is passed in a special variable rather than through the
;;; C payload pointer.

(defstruct (input (:conc-name input-))
  (reader nil)                          ; function, for PARSE-INPUT
  (base nil)                            ; pointer to pinned octets, or NIL
  (length 0)                            ; number of octets at BASE
  (progress nil)                        ; function, or NIL
  (encoding :utf-8)
  (decoder nil)                         ; function, or NIL
  (chunk nil)                           ; octets the parser is reading from
  (chunk-address 0)                     ; where the C parser sees them
  (buffer (cffi:null-pointer))          ; holds the chunk last read
  (capacity 0)
  (condition nil)                       ; error raised inside a callback
  (cancelled nil))

(defvar *input* nil
  "The INPUT of the parse in progress on this thread.")

(defun store-chunk (input octets)
  "Copy OCTETS into INPUT's foreign buffer, which the parser reads from until
it asks for the next chunk."
  (let ((length (length octets)))
    (when (> length (input-capacity input))
      (unless (cffi:null-pointer-p (input-buffer input))
        (cffi:foreign-free (input-buffer input)))
      (setf (input-capacity input) (max length 4096)
            (input-buffer input) (cffi:foreign-alloc :uint8
                                                     :count (input-capacity input))))
    (cffi:with-pointer-to-vector-data (data octets)
      (cffi:foreign-funcall "memcpy" :pointer (input-buffer input)
                                     :pointer data :size length :pointer))
    (setf (input-chunk input) octets
          (input-chunk-address input) (cffi:pointer-address (input-buffer input)))
    (input-buffer input)))

;; The third parameter is a TSPoint passed by value.  It is two 32 bit
;; integers, which the calling conventions of arm64 and x86-64 pass in one
;; integer register, so it is received here as a 64 bit integer.
(cffi:defcallback read-input :pointer
    ((payload :pointer) (byte-index :uint32) (position :uint64)
     (bytes-read :pointer))
  (declare (ignore payload))
  ;; CFFI compiles callbacks for speed, which makes SBCL list every missed
  ;; optimization.  None matter next to the cost of the call itself.
  #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((input *input*))
    (flet ((chunk (pointer length)
             (setf (cffi:mem-ref bytes-read :uint32) length)
             pointer))
      (cond ((or (null input) (input-condition input))
             (chunk (cffi:null-pointer) 0))
            ((input-base input)
             (if (< byte-index (input-length input))
                 (chunk (cffi:inc-pointer (input-base input) byte-index)
                        (- (input-length input) byte-index))
                 (chunk (cffi:null-pointer) 0)))
            (t
             ;; An error must not unwind through the C parser, so it is kept
             ;; and signalled again once the parser has returned.
             (handler-case
                 (let* ((text (funcall (the function (input-reader input)) byte-index
                                       (make-point (ldb (byte 32 0) position)
                                                   (ldb (byte 32 32) position))))
                        (octets (and text
                                     (ensure-octets text (input-encoding input)))))
                   (if (and octets (plusp (length octets)))
                       (chunk (store-chunk input octets) (length octets))
                       (chunk (cffi:null-pointer) 0)))
               (error (condition)
                 (setf (input-condition input) condition)
                 (chunk (cffi:null-pointer) 0))))))))

;; Reads one character for the lexer when the text is in an encoding that
;; tree-sitter does not know.  STRING points into the chunk handed out by
;; READ-INPUT, so the decoder function can be given the Lisp octets instead.
(cffi:defcallback decode-input :uint32
    ((string :pointer) (length :uint32) (code-point :pointer))
  #+sbcl (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let* ((input *input*)
         (chunk (and input (input-chunk input)))
         (start (and chunk (- (cffi:pointer-address string)
                              (input-chunk-address input)))))
    (flet ((result (code consumed)
             (setf (cffi:mem-ref code-point :int32) code)
             consumed))
      (if (or (null chunk)
              (input-condition input)
              (not (<= 0 start (+ start length) (length chunk))))
          ;; Nothing sensible can be decoded: skip what is left.
          (result -1 length)
          (handler-case
              (multiple-value-bind (code consumed)
                  (funcall (the function (input-decoder input))
                           chunk start (+ start length))
                (result (if (integerp code) code -1)
                        (if (and (integerp consumed) (<= 0 consumed length))
                            consumed
                            (min 1 length))))
            (error (condition)
              (setf (input-condition input) condition)
              (result -1 length)))))))

(cffi:defcallback parse-progress :bool ((state :pointer))
  (let* ((input *input*)
         (progress (and input (input-progress input))))
    (and progress
         (handler-case
             (when (funcall (the function progress)
                            (cffi:foreign-slot-value
                             state '(:struct ffi:ts-parse-state)
                             'ffi::current-byte-offset)
                            (cffi:foreign-slot-value
                             state '(:struct ffi:ts-parse-state)
                             'ffi::has-error))
               (setf (input-cancelled input) t))
           (error (condition)
             (setf (input-condition input) condition)
             t)))))

(defun parse-with-callbacks (parser input old-tree)
  "Run PARSER over INPUT.  Returns a pointer to the new tree, or NIL if the
progress function cancelled the parse."
  (let ((*input* input))
    (unwind-protect
         (let ((pointer
                 (ffi:ts-parser-parse-with-options
                  (pointer parser)
                  (if old-tree (pointer old-tree) (cffi:null-pointer))
                  (list 'ffi::payload (cffi:null-pointer)
                        'ffi::read-function (cffi:callback read-input)
                        'ffi::encoding (cffi:foreign-enum-value
                                        'ffi:input-encoding
                                        (foreign-encoding (input-encoding input)
                                                          (input-decoder input)))
                        'ffi::decode (if (input-decoder input)
                                         (cffi:callback decode-input)
                                         (cffi:null-pointer)))
                  (list 'ffi::payload (cffi:null-pointer)
                        'ffi::progress-callback
                        (if (input-progress input)
                            (cffi:callback parse-progress)
                            (cffi:null-pointer))))))
           (cond ((input-condition input)
                  (unless (cffi:null-pointer-p pointer)
                    (ffi:ts-tree-delete pointer))
                  (ffi:ts-parser-reset (pointer parser))
                  (error (input-condition input)))
                 ((not (cffi:null-pointer-p pointer))
                  pointer)
                 ((input-cancelled input)
                  nil)
                 (t
                  (error 'parse-failure :parser parser))))
      (unless (cffi:null-pointer-p (input-buffer input))
        (cffi:foreign-free (input-buffer input))))))

(defun make-tree (parser pointer source encoding)
  (let ((condition (take-logger-error parser)))
    (when condition
      (when pointer (ffi:ts-tree-delete pointer))
      (ffi:ts-parser-reset (pointer parser))
      (error condition)))
  (and pointer
       (make-instance 'tree :pointer pointer
                            :language (parser-language parser)
                            :source source
                            :encoding encoding)))

;;; ---------------------------------------------------------------------------
;;; Entry points

(defun parse-octets (parser octets
                     &key old-tree progress (encoding :utf-8) decoder)
  "Parse OCTETS, a vector of encoded text, and return a TREE.

PARSER is a PARSER, or a LANGUAGE or language name to parse with.  OLD-TREE
is a previous tree of the same document that has been brought up to date with
TREE-EDIT; passing it makes the parse incremental.

ENCODING says how OCTETS is encoded: :UTF-8 (the default), :UTF-16LE or
:UTF-16BE.  Every byte offset and column of the resulting tree counts bytes of
that encoding.

Text in any other encoding can be parsed by passing DECODER, a function that
reads one character.  It is called with a vector of octets and the START and
END of the part of it that is still to be read, and returns two values: the
character's code point, or NIL if the octets at START are not valid, and the
number of octets the character takes up.  ENCODING is then the name Babel
knows the encoding by, such as :LATIN-1; it is used to encode strings for the
parser and to decode node text.  The decoder is called for every character,
so it should be fast.

PROGRESS, if given, is a function that the parser calls every so often with
the byte offset it has reached and a flag that is true once it has met a
syntax error.  If the function returns true the parse is cancelled and NIL is
returned instead of a tree.  A cancelled PARSER object picks up where it
stopped when asked to parse the same text again; call PARSER-RESET first to
parse something else."
  (let ((octets (ensure-octets octets encoding))
        (c-encoding (foreign-encoding encoding decoder)))
    (call-with-parser
     (lambda (parser)
       (take-logger-error parser)
       (make-tree
        parser
        (cffi:with-pointer-to-vector-data (data octets)
          (if (or progress decoder)
              (parse-with-callbacks
               parser
               (make-input :base data :length (length octets)
                           :progress (as-function progress)
                           :encoding encoding
                           :decoder (as-function decoder)
                           :chunk octets
                           :chunk-address (cffi:pointer-address data))
               old-tree)
              (let ((pointer (ffi:ts-parser-parse-string-encoding
                              (pointer parser)
                              (if old-tree (pointer old-tree) (cffi:null-pointer))
                              data (length octets) c-encoding)))
                (when (cffi:null-pointer-p pointer)
                  (error 'parse-failure :parser parser))
                pointer)))
        octets encoding))
     parser)))

(defun parse-string (parser string
                     &key old-tree progress (encoding :utf-8) decoder)
  "Parse the Lisp STRING and return a TREE.  See PARSE-OCTETS.

STRING is handed to the parser encoded in ENCODING.  Tree-sitter positions
are byte offsets into that encoding, not character indices; use NODE-TEXT to
get the text of a node.  Choose :UTF-16LE when the offsets must line up with
an editor that counts UTF-16 code units: each offset is then twice a code
unit index."
  (parse-octets parser (string-octets string encoding)
                :old-tree old-tree :progress progress :encoding encoding
                :decoder decoder))

(defun parse-file (parser pathname
                   &key old-tree progress (encoding :utf-8) decoder)
  "Parse the file PATHNAME, whose contents are in ENCODING, and return a TREE.
The file is taken as it is: a byte order mark is not removed.  See
PARSE-OCTETS."
  (parse-octets parser
                (with-open-file (stream pathname :element-type '(unsigned-byte 8))
                  (let ((octets (make-array (file-length stream)
                                            :element-type '(unsigned-byte 8))))
                    (read-sequence octets stream)
                    octets))
                :old-tree old-tree :progress progress :encoding encoding
                :decoder decoder))

(defun parse-input (parser reader
                    &key old-tree progress (encoding :utf-8) decoder)
  "Parse text that is supplied piece by piece, and return a TREE.  This is the
way to parse a document that is not held as one string, such as an editor
buffer.

READER is a function of two arguments, a byte offset and the POINT at that
offset.  It returns some of the document's text starting at that offset, as a
string or as a vector of octets in ENCODING; how much is up to READER.  Offsets
and point columns count bytes of ENCODING.  It returns
NIL or an empty sequence when the offset is at or past the end.  The parser
may ask for offsets in any order.

PARSER, OLD-TREE, PROGRESS, ENCODING and DECODER are as for PARSE-OCTETS.

The tree has no source text attached, so NODE-TEXT signals MISSING-SOURCE
unless you store the document's octets with (SETF TREE-SOURCE).

An error signalled by READER or PROGRESS stops the parse and is signalled
again from PARSE-INPUT, and so is one signalled by DECODER.  Other non-local exits from these functions, such as
THROW, must be avoided: they would unwind through the C parser."
  (foreign-encoding encoding decoder)   ; reject a bad encoding early
  (call-with-parser
   (lambda (parser)
     (take-logger-error parser)
     (make-tree parser
                (parse-with-callbacks
                 parser
                 (make-input :reader (as-function reader)
                             :progress (as-function progress)
                             :encoding encoding
                             :decoder (as-function decoder))
                 old-tree)
                nil encoding))
   parser))
