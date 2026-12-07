;;;; parser.lisp -- parsers

(in-package #:tree-sitter)

(defclass parser (foreign-object)
  ((language :initform nil :reader parser-language
             :documentation "The LANGUAGE the parser is set up for, or NIL."))
  (:documentation "A parser. A parser must not be used from two threads at once."))

(defmethod destructor ((parser parser))
  (lambda (pointer) (ffi:ts-parser-delete pointer)))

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

(defun parser-reset (parser)
  "Make PARSER forget the state of an interrupted parse."
  (ffi:ts-parser-reset (pointer parser))
  parser)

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
    (input-buffer input)))

;; The third parameter is a TSPoint passed by value.  It is two 32 bit
;; integers, which the calling conventions of arm64 and x86-64 pass in one
;; integer register, so it is received here as a 64 bit integer.
(cffi:defcallback read-input :pointer
    ((payload :pointer) (byte-index :uint32) (position :uint64)
     (bytes-read :pointer))
  (declare (ignore payload))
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
                 (let* ((text (funcall (input-reader input) byte-index
                                       (make-point (ldb (byte 32 0) position)
                                                   (ldb (byte 32 32) position))))
                        (octets (and text (ensure-octets text))))
                   (if (and octets (plusp (length octets)))
                       (chunk (store-chunk input octets) (length octets))
                       (chunk (cffi:null-pointer) 0)))
               (error (condition)
                 (setf (input-condition input) condition)
                 (chunk (cffi:null-pointer) 0))))))))

(cffi:defcallback parse-progress :bool ((state :pointer))
  (let* ((input *input*)
         (progress (and input (input-progress input))))
    (and progress
         (handler-case
             (when (funcall progress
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
                                        'ffi:input-encoding :utf8)
                        'ffi::decode (cffi:null-pointer))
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

(defun make-tree (parser pointer source)
  (and pointer
       (make-instance 'tree :pointer pointer
                            :language (parser-language parser)
                            :source source)))

;;; ---------------------------------------------------------------------------
;;; Entry points

(defun parse-octets (parser octets &key old-tree progress)
  "Parse OCTETS, a vector of UTF-8 encoded bytes, and return a TREE.

PARSER is a PARSER, or a LANGUAGE or language name to parse with.  OLD-TREE
is a previous tree of the same document that has been brought up to date with
TREE-EDIT; passing it makes the parse incremental.

PROGRESS, if given, is a function that the parser calls every so often with
the byte offset it has reached and a flag that is true once it has met a
syntax error.  If the function returns true the parse is cancelled and NIL is
returned instead of a tree.  A cancelled PARSER object picks up where it
stopped when asked to parse the same text again; call PARSER-RESET first to
parse something else."
  (let ((octets (ensure-octets octets)))
    (call-with-parser
     (lambda (parser)
       (make-tree
        parser
        (cffi:with-pointer-to-vector-data (data octets)
          (if progress
              (parse-with-callbacks
               parser
               (make-input :base data :length (length octets) :progress progress)
               old-tree)
              (let ((pointer (ffi:ts-parser-parse-string-encoding
                              (pointer parser)
                              (if old-tree (pointer old-tree) (cffi:null-pointer))
                              data (length octets) :utf8)))
                (when (cffi:null-pointer-p pointer)
                  (error 'parse-failure :parser parser))
                pointer)))
        octets))
     parser)))

(defun parse-string (parser string &key old-tree progress)
  "Parse the Lisp STRING and return a TREE.  See PARSE-OCTETS.

Tree-sitter positions are byte offsets into the UTF-8 encoding of STRING,
not character indices; use NODE-TEXT to get the text of a node."
  (parse-octets parser (string-octets string)
                :old-tree old-tree :progress progress))

(defun parse-file (parser pathname &key old-tree progress)
  "Parse the UTF-8 encoded file PATHNAME and return a TREE.  See PARSE-OCTETS."
  (parse-octets parser
                (with-open-file (stream pathname :element-type '(unsigned-byte 8))
                  (let ((octets (make-array (file-length stream)
                                            :element-type '(unsigned-byte 8))))
                    (read-sequence octets stream)
                    octets))
                :old-tree old-tree :progress progress))

(defun parse-input (parser reader &key old-tree progress)
  "Parse text that is supplied piece by piece, and return a TREE.  This is the
way to parse a document that is not held as one string, such as an editor
buffer.

READER is a function of two arguments, a byte offset and the POINT at that
offset.  It returns some of the document's text starting at that offset, as a
string or as a vector of UTF-8 octets; how much is up to READER.  It returns
NIL or an empty sequence when the offset is at or past the end.  The parser
may ask for offsets in any order.

PARSER, OLD-TREE and PROGRESS are as for PARSE-OCTETS.

The tree has no source text attached, so NODE-TEXT signals MISSING-SOURCE
unless you store the document's octets with (SETF TREE-SOURCE).

An error signalled by READER or PROGRESS stops the parse and is signalled
again from PARSE-INPUT.  Other non-local exits from these functions, such as
THROW, must be avoided: they would unwind through the C parser."
  (call-with-parser
   (lambda (parser)
     (make-tree parser
                (parse-with-callbacks
                 parser (make-input :reader reader :progress progress) old-tree)
                nil))
   parser))
