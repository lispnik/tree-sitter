;;;; conditions.lisp -- conditions and foreign object lifetime management

(in-package #:tree-sitter)

(define-condition tree-sitter-error (error) ()
  (:documentation "Base class of all errors signalled by this library."))

(define-condition language-error (tree-sitter-error)
  ((name :initarg :name :reader language-error-name)))

(define-condition language-not-found (language-error)
  ((reason :initarg :reason :initform nil :reader language-error-reason))
  (:report (lambda (c stream)
             (format stream "Cannot load a tree-sitter grammar for ~S~@[: ~A~]"
                     (language-error-name c) (language-error-reason c)))))

(define-condition language-version-mismatch (language-error)
  ((abi-version :initarg :abi-version :reader language-error-abi-version))
  (:report (lambda (c stream)
             (format stream "Grammar ~S has ABI version ~D, but this ~
                             libtree-sitter supports versions ~D to ~D."
                     (language-error-name c) (language-error-abi-version c)
                     +min-compatible-language-version+ +language-version+))))

(define-condition parse-failure (tree-sitter-error)
  ((parser :initarg :parser :reader parse-failure-parser))
  (:report "tree-sitter did not produce a tree (does the parser have a language?)"))

(define-condition invalid-parse-state (tree-sitter-error)
  ((state :initarg :state :reader invalid-parse-state-state)
   (language :initarg :language :reader invalid-parse-state-language))
  (:report (lambda (c stream)
             (format stream "~S is not a parse state of ~A."
                     (invalid-parse-state-state c)
                     (invalid-parse-state-language c)))))

(define-condition missing-source (tree-sitter-error)
  ((tree :initarg :tree :reader missing-source-tree))
  (:report "The tree has no source text attached, so node text is unavailable."))

(define-condition use-after-free (tree-sitter-error)
  ((object :initarg :object :reader use-after-free-object))
  (:report (lambda (c stream)
             (format stream "~S has already been freed."
                     (use-after-free-object c)))))

(define-condition query-syntax-error (tree-sitter-error)
  ((kind :initarg :kind :reader query-error-kind)
   (offset :initarg :offset :reader query-error-offset)
   (source :initarg :source :reader query-error-source)
   (detail :initarg :detail :initform nil :reader query-error-detail))
  (:report (lambda (c stream)
             (let* ((source (query-error-source c))
                    (offset (min (query-error-offset c) (length source)))
                    (line-start (let ((p (position #\Newline source
                                                   :end offset :from-end t)))
                                  (if p (1+ p) 0)))
                    (line-end (or (position #\Newline source :start offset)
                                  (length source))))
               (format stream "Invalid query (~(~A~) error) at offset ~D~@[: ~A~]:~%  ~A~%  ~V@T^"
                       (query-error-kind c) (query-error-offset c)
                       (query-error-detail c)
                       (subseq source line-start line-end)
                       (- offset line-start))))))

;;; ---------------------------------------------------------------------------
;;; Foreign objects
;;;
;;; Parsers, trees, cursors and queries wrap a C pointer.  Each one gets a
;;; finalizer, so they are reclaimed by the garbage collector; FREE releases
;;; one deterministically and WITH-FREEING does so at the end of a scope.

(defclass foreign-object ()
  ((pointer :initarg :pointer :initform nil :accessor %pointer)))

(declaim (inline pointer))
(defun pointer (object)
  "The live C pointer of OBJECT; signals USE-AFTER-FREE once it was freed."
  (or (%pointer object)
      (error 'use-after-free :object object)))

(defgeneric destructor (object)
  (:documentation "Return a function of one argument that releases the C
pointer of an object like OBJECT.  It must not close over OBJECT."))

(defmethod initialize-instance :after ((object foreign-object) &key)
  (let ((pointer (%pointer object))
        (destructor (destructor object)))
    (when pointer
      (trivial-garbage:finalize object (lambda () (funcall destructor pointer))))))

;;; Tables shared by all threads are read and written under a lock.

(defmacro define-lock (name title)
  `(defvar ,name (bt2:make-recursive-lock :name ,title)))

(defmacro with-lock ((lock) &body body)
  `(bt2:with-recursive-lock-held (,lock) ,@body))

(define-lock *free-lock* "tree-sitter free")

(defgeneric free (object)
  (:documentation "Release the foreign memory held by OBJECT right now.
Freeing twice is harmless, even from two threads at once; using OBJECT
afterwards signals USE-AFTER-FREE.")
  (:method ((object foreign-object))
    (let ((pointer (with-lock (*free-lock*)
                     (shiftf (%pointer object) nil))))
      (when pointer
        (trivial-garbage:cancel-finalization object)
        (funcall (destructor object) pointer)))
    (values)))

(defmacro with-freeing (bindings &body body)
  "Like LET*, but every bound object is released with FREE on exit."
  (if (null bindings)
      `(progn ,@body)
      (destructuring-bind ((var form) &rest more) bindings
        `(let ((,var ,form))
           (unwind-protect (with-freeing ,more ,@body)
             (when ,var (free ,var)))))))

;;; ---------------------------------------------------------------------------
;;; Small helpers

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun foreign-encoding (encoding decoder)
  "The C name for text in ENCODING.  Tree-sitter reads :UTF-8, :UTF-16LE and
:UTF-16BE by itself; anything else needs a DECODER function."
  (cond (decoder :custom)
        ((eq encoding :utf-8) :utf8)
        ((eq encoding :utf-16le) :utf16le)
        ((eq encoding :utf-16be) :utf16be)
        (t (error "Tree-sitter cannot read ~S text by itself: pass a :DECODER ~
                   function, or use :UTF-8, :UTF-16LE or :UTF-16BE."
                  encoding))))

(defun string-octets (string &optional (encoding :utf-8))
  (babel:string-to-octets string :encoding encoding))

(defun ensure-octets (data &optional (encoding :utf-8))
  "DATA as a vector of octets; a string is encoded in ENCODING."
  (etypecase data
    (octets data)
    (string (string-octets data encoding))
    (vector (coerce data 'octets))))

(defun as-function (designator)
  "DESIGNATOR, a function or the name of one, as a function object; NIL stays
NIL."
  (and designator (coerce designator 'function)))

(defmacro with-utf8 ((pointer length string) &body body)
  "Bind POINTER to the UTF-8 encoding of STRING and LENGTH to its byte count."
  `(cffi:with-foreign-string ((,pointer ,length) ,string
                              :encoding :utf-8 :null-terminated-p nil)
     ,@body))

(defun byte-offset-point (source byte-offset &key (encoding :utf-8))
  "The POINT (row and byte column) of BYTE-OFFSET within SOURCE, which is a
string or a vector of octets in ENCODING (:UTF-8, :UTF-16LE or :UTF-16BE).
BYTE-OFFSET counts bytes of that encoding."
  (let* ((octets (ensure-octets source encoding))
         (end (min byte-offset (length octets)))
         (row 0)
         (line-start 0))
    (ecase encoding
      (:utf-8
       (setf row (count 10 octets :end end)
             line-start (let ((p (position 10 octets :end end :from-end t)))
                          (if p (1+ p) 0))))
      ((:utf-16le :utf-16be)
       ;; A newline is the 16 bit code unit 10.
       (multiple-value-bind (low high) (if (eq encoding :utf-16le)
                                           (values 0 1)
                                           (values 1 0))
         (loop for i from 0 below (1- end) by 2
               when (and (= 10 (aref octets (+ i low)))
                         (= 0 (aref octets (+ i high))))
                 do (incf row)
                    (setf line-start (+ i 2))))))
    (make-point row (- end line-start))))
