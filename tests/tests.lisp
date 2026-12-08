;;;; tests/tests.lisp
;;;;
;;;; The suite needs the Python grammar (libtree-sitter-python).  Tests are
;;;; skipped, not failed, when it is not installed.

(in-package #:tree-sitter/tests)

(def-suite tree-sitter
  :description "Tests for the tree-sitter bindings.")

(in-suite tree-sitter)

(defun run-tests ()
  "Run the whole suite.  Returns true if every test passed."
  (run! 'tree-sitter))

(defvar *python*
  (handler-case (ts:load-language "python")
    (ts:language-not-found () nil)))

(defmacro python-test (name &body body)
  "Define a test that is skipped when the Python grammar is unavailable."
  `(test ,name
     (if *python*
         (progn ,@body)
         (skip "The Python grammar (libtree-sitter-python) is not installed."))))

(defparameter *source*
  (format nil "def add(a, b):~%    return a + b~%~%total = add(1, 2)  # sum~%"))

(defun parse (&optional (source *source*))
  (ts:parse-string *python* source))

(defun root (&optional (source *source*))
  (ts:tree-root-node (parse source)))

(defun find-node (root type)
  "The first node of TYPE under ROOT, in document order."
  (ts:do-tree (node root)
    (when (string= type (ts:node-type node))
      (return node))))

(defun point= (point row column)
  (and (= row (ts:point-row point)) (= column (ts:point-column point))))

;;; ---------------------------------------------------------------------------
;;; Languages

(python-test language-metadata
  (is (string= "python" (ts:language-name *python*)))
  (is (<= ts:+min-compatible-language-version+
          (ts:language-abi-version *python*)
          ts:+language-version+))
  (is (plusp (ts:language-symbol-count *python*)))
  (is (plusp (ts:language-state-count *python*)))
  (is (plusp (ts:language-field-count *python*)))
  (let ((version (ts:language-version *python*)))
    (is (or (null version)
            (and (= 3 (length version)) (every #'integerp version))))))

(python-test language-is-cached
  (is (eq *python* (ts:load-language :python)))
  (is (eq *python* (ts:load-language "PYTHON")))
  (is (eq *python* (ts:ensure-language *python*)))
  (is (member "python" (ts:available-languages) :test #'string=)))

(python-test language-symbols-and-fields
  (let ((id (ts:language-symbol-id *python* "function_definition")))
    (is (integerp id))
    (is (string= "function_definition" (ts:language-symbol-name *python* id)))
    (is (eq :regular (ts:language-symbol-type *python* id))))
  (let ((id (ts:language-symbol-id *python* "def" :named nil)))
    (is (integerp id))
    (is (eq :anonymous (ts:language-symbol-type *python* id))))
  (is (null (ts:language-symbol-id *python* "no_such_node_type")))
  (let ((id (ts:language-field-id *python* "name")))
    (is (integerp id))
    (is (string= "name" (ts:language-field-name *python* id))))
  (is (null (ts:language-field-id *python* "no_such_field")))
  (is (listp (ts:language-supertypes *python*))))

(python-test language-parseable
  (is (eq t (ts:language-parseable-p *python*)))
  (is (eq t (ts:language-parseable-p (ts:tree-language (parse)))))
  (is (eq t (ts:language-parseable-p (ts:node-language (root))))))

(python-test language-copy
  (let ((copy (ts:language-copy *python*)))
    (is (not (eq copy *python*)))
    (is (string= "python" (ts:language-name copy)))
    (is (= (ts:language-symbol-count *python*) (ts:language-symbol-count copy)))
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string copy "pass")))))))

(test language-not-found
  (signals ts:language-not-found
    (ts:load-language "surely-no-such-language"))
  (signals ts:language-not-found
    (ts:load-language "bogus" :library "/nonexistent/libtree-sitter-bogus.so")))

;;; ---------------------------------------------------------------------------
;;; Parsing

(python-test parse-string
  (let* ((tree (parse))
         (root (ts:tree-root-node tree)))
    (is (eq *python* (ts:tree-language tree)))
    (is (string= "module" (ts:node-type root)))
    (is (not (ts:node-has-error-p root)))
    (is (= 3 (ts:node-child-count root)))
    (is (string= *source* (ts:node-text root)))
    (is (eq tree (ts:node-tree root)))))

(python-test parse-with-parser-object
  (let ((parser (ts:make-parser)))
    (is (null (ts:parser-language parser)))
    (signals ts:parse-failure (ts:parse-string parser "x = 1"))
    (setf (ts:parser-language parser) "python")
    (is (eq *python* (ts:parser-language parser)))
    (is (string= "module"
                 (ts:node-type (ts:tree-root-node (ts:parse-string parser "x = 1")))))
    ;; A parser can be reused.
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))
    (ts:parser-reset parser)
    (ts:free parser)
    (signals ts:use-after-free (ts:parse-string parser "x = 1"))))

(python-test parse-octets-and-file
  (let ((octets (babel:string-to-octets *source* :encoding :utf-8)))
    (is (string= (ts:node-string (root))
                 (ts:node-string (ts:tree-root-node (ts:parse-octets *python* octets)))))
    (uiop:with-temporary-file (:pathname path :stream stream :type "py"
                               :element-type '(unsigned-byte 8))
      (write-sequence octets stream)
      (finish-output stream)
      :close-stream
      (is (string= (ts:node-string (root))
                   (ts:node-string (ts:tree-root-node (ts:parse-file *python* path))))))))

(python-test syntax-errors
  (let ((root (root "def (:")))
    (is (ts:node-has-error-p root))
    (is (find-node root "ERROR"))
    (is (ts:node-error-p (find-node root "ERROR")))))

(python-test non-ascii-source
  ;; Offsets are bytes: "é" takes two of them.
  (let* ((root (root "é = 'ü'"))
         (name (find-node root "identifier"))
         (string (find-node root "string")))
    (is (string= "é" (ts:node-text name)))
    (is (= 0 (ts:node-start-byte name)))
    (is (= 2 (ts:node-end-byte name)))
    (is (string= "'ü'" (ts:node-text string)))
    (is (= 5 (ts:node-start-byte string)))
    (is (point= (ts:node-start-point string) 0 5))))

(python-test included-ranges
  (let* ((source "xxxxx a = 1 yyyyy")
         (range (ts:make-range :start-point (ts:make-point 0 6)
                               :end-point (ts:make-point 0 11)
                               :start-byte 6 :end-byte 11))
         (parser (ts:make-parser *python*)))
    (setf (ts:parser-included-ranges parser) (list range))
    (is (equalp (list range) (ts:parser-included-ranges parser)))
    (let* ((tree (ts:parse-string parser source))
           (root (ts:tree-root-node tree)))
      (is (not (ts:node-has-error-p root)))
      (is (string= "a = 1" (ts:node-text (find-node root "assignment"))))
      (is (equalp (list range) (ts:tree-included-ranges tree))))
    (setf (ts:parser-included-ranges parser) nil)
    (is (ts:node-has-error-p (ts:tree-root-node (ts:parse-string parser source))))))

;;; ---------------------------------------------------------------------------
;;; Parsing from a reader function, progress and cancellation

(defun chunk-reader (source chunk-size &optional record)
  "A reader for PARSE-INPUT that hands out SOURCE a few octets at a time.
RECORD, if given, is called with each offset and point requested."
  (let ((octets (babel:string-to-octets source :encoding :utf-8)))
    (lambda (offset point)
      (when record (funcall record offset point))
      (when (< offset (length octets))
        (subseq octets offset (min (length octets) (+ offset chunk-size)))))))

(python-test parse-input
  (let ((expected (ts:node-string (root))))
    (dolist (size '(1 7 4096))
      (let ((tree (ts:parse-input *python* (chunk-reader *source* size))))
        (is (string= expected (ts:node-string (ts:tree-root-node tree))))
        (is (eq *python* (ts:tree-language tree)))))
    ;; A reader may return strings, and may be used with a parser object.
    (let ((parser (ts:make-parser *python*)))
      (is (string= expected
                   (ts:node-string
                    (ts:tree-root-node
                     (ts:parse-input parser
                                     (lambda (offset point)
                                       (declare (ignore point))
                                       (when (< offset (length *source*))
                                         (subseq *source* offset)))))))))
    ;; An empty document.
    (is (string= "(module)"
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-input *python* (constantly nil))))))))

(python-test parse-input-points-and-text
  ;; The reader is told the point of every offset it is asked for.
  (let* ((source (format nil "é = 1~%def f():~%    return 'ü'~%"))
         (requests '())
         (tree (ts:parse-input *python*
                               (chunk-reader source 5
                                             (lambda (offset point)
                                               (push (cons offset point) requests))))))
    (is (not (ts:node-has-error-p (ts:tree-root-node tree))))
    (is (> (length requests) 3))
    (is (every (lambda (request)
                 (equalp (cdr request) (ts:byte-offset-point source (car request))))
               requests))
    ;; No text is attached unless the caller supplies it.
    (signals ts:missing-source (ts:node-text (ts:tree-root-node tree)))
    (setf (ts:tree-source tree) (babel:string-to-octets source :encoding :utf-8))
    (is (string= "'ü'" (ts:node-text (find-node (ts:tree-root-node tree) "string"))))))

(python-test parse-input-incremental
  (let* ((old-source "x = 1")
         (new-source "x = 10 + y")
         (tree (ts:parse-input *python* (chunk-reader old-source 3))))
    (ts:tree-edit tree (ts:make-input-edit
                        :start-byte 5 :old-end-byte 5 :new-end-byte 10
                        :start-point (ts:make-point 0 5)
                        :old-end-point (ts:make-point 0 5)
                        :new-end-point (ts:make-point 0 10)))
    (is (string= (ts:node-string (root new-source))
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-input *python* (chunk-reader new-source 3)
                                   :old-tree tree)))))))

(python-test parse-input-reader-error
  (let ((parser (ts:make-parser *python*))
        (calls 0))
    (signals division-by-zero
      (ts:parse-input parser (lambda (offset point)
                               (declare (ignore offset point))
                               (if (< (incf calls) 3)
                                   "x = 1; "
                                   (error 'division-by-zero)))))
    ;; The parser is left in a usable state.
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))))

(defparameter *long-source*
  (apply #'concatenate 'string (loop repeat 2000 collect *source*)))

(python-test parse-progress
  (let* ((offsets '())
         (tree (ts:parse-string *python* *long-source*
                                :progress (lambda (offset has-error)
                                            (declare (ignore has-error))
                                            (push offset offsets)
                                            nil))))
    (is (typep tree 'ts:tree))
    (is (= 6000 (ts:node-child-count (ts:tree-root-node tree))))
    (is (plusp (length offsets)))
    (is (apply #'>= offsets))           ; pushed, so newest first
    (is (<= (first offsets) (length *long-source*))))
  ;; The same through a reader function.
  (let ((calls 0))
    (is (typep (ts:parse-input *python* (chunk-reader *long-source* 1000)
                               :progress (lambda (offset has-error)
                                           (declare (ignore offset has-error))
                                           (incf calls)
                                           nil))
               'ts:tree))
    (is (plusp calls))))

(python-test parse-cancellation
  (let ((parser (ts:make-parser *python*))
        (calls 0))
    (flet ((stop-after (limit)
             (lambda (offset has-error)
               (declare (ignore has-error))
               (incf calls)
               (> offset limit))))
      (is (null (ts:parse-string parser *long-source* :progress (stop-after 10000))))
      (is (plusp calls))
      ;; Asked again, the parser carries on from where it stopped.
      (let ((tree (ts:parse-string parser *long-source*)))
        (is (= 6000 (ts:node-child-count (ts:tree-root-node tree)))))
      ;; After a reset it can parse something else.
      (is (null (ts:parse-input parser (chunk-reader *long-source* 500)
                                :progress (stop-after 10000))))
      (ts:parser-reset parser)
      (is (string= "(module (pass_statement))"
                   (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))))
  ;; With a language instead of a parser, cancelling just returns NIL.
  (is (null (ts:parse-string *python* *long-source* :progress (constantly t))))
  ;; An error in the progress function is signalled to the caller.
  (signals division-by-zero
    (ts:parse-string *python* *long-source*
                     :progress (lambda (offset has-error)
                                 (declare (ignore offset has-error))
                                 (error 'division-by-zero)))))

;;; ---------------------------------------------------------------------------
;;; UTF-16 input

(defparameter *wide-source* (format nil "é = '𝄞'~%name = 1~%")
  "Text with a two byte character and one outside the basic plane.")

(python-test utf-16-parse-string
  (dolist (encoding '(:utf-16le :utf-16be))
    (let* ((tree (ts:parse-string *python* *wide-source* :encoding encoding))
           (root (ts:tree-root-node tree))
           (string (find-node root "string"))
           (name (find-node (ts:node-named-child root 1) "identifier")))
      (is (eq encoding (ts:tree-encoding tree)))
      (is (not (ts:node-has-error-p root)))
      (is (string= (ts:node-string (root *wide-source*)) (ts:node-string root)))
      ;; Offsets and columns count bytes of UTF-16: two per code unit.
      (is (= 0 (ts:node-start-byte root)))
      (is (= 36 (ts:node-end-byte root)))
      (is (= 8 (ts:node-start-byte string)))
      (is (= 16 (ts:node-end-byte string)))  ; quote, surrogate pair, quote
      (is (point= (ts:node-start-point string) 0 8))
      (is (point= (ts:node-start-point name) 1 0))
      (is (point= (ts:node-end-point name) 1 8))
      ;; Text comes back decoded.
      (is (string= "'𝄞'" (ts:node-text string)))
      (is (string= "name" (ts:node-text name)))
      (is (string= *wide-source* (ts:node-text root)))
      (is (eq encoding (ts:tree-encoding (ts:tree-copy tree))))))
  (is (eq :utf-8 (ts:tree-encoding (parse))))
  (signals error (ts:parse-string *python* "x = 1" :encoding :latin-1)))

(python-test utf-16-octets-file-and-input
  (let ((octets (babel:string-to-octets *wide-source* :encoding :utf-16le))
        (expected (ts:node-string (root *wide-source*))))
    (is (string= expected
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-octets *python* octets :encoding :utf-16le)))))
    (uiop:with-temporary-file (:pathname path :stream stream :type "py"
                               :element-type '(unsigned-byte 8))
      (write-sequence octets stream)
      (finish-output stream)
      :close-stream
      (let ((tree (ts:parse-file *python* path :encoding :utf-16le)))
        (is (string= expected (ts:node-string (ts:tree-root-node tree))))
        (is (string= "'𝄞'" (ts:node-text (find-node (ts:tree-root-node tree)
                                                    "string"))))))
    ;; A reader handing out octets two code units at a time, checked against
    ;; the points it is given.
    (let* ((requests '())
           (tree (ts:parse-input
                  *python*
                  (lambda (offset point)
                    (push (cons offset point) requests)
                    (when (< offset (length octets))
                      (subseq octets offset (min (length octets) (+ offset 4)))))
                  :encoding :utf-16le)))
      (is (string= expected (ts:node-string (ts:tree-root-node tree))))
      (is (every (lambda (request)
                   (equalp (cdr request)
                           (ts:byte-offset-point *wide-source* (car request)
                                                 :encoding :utf-16le)))
                 requests)))
    ;; A reader handing out strings: they are encoded for the parser.
    (is (string= expected
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-input *python*
                                   (lambda (offset point)
                                     (declare (ignore point))
                                     (when (zerop offset) *wide-source*))
                                   :encoding :utf-16be)))))
    ;; With progress, which takes the other code path for whole documents.
    (is (string= expected
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-string *python* *wide-source*
                                    :encoding :utf-16le
                                    :progress (constantly nil))))))))

(python-test utf-16-queries
  (let* ((root (ts:tree-root-node
                (ts:parse-string *python* *wide-source* :encoding :utf-16le)))
         (query (ts:make-query *python* "((identifier) @id (#eq? @id \"é\"))")))
    (is (equal '("é") (mapcar (lambda (capture)
                                (ts:node-text (ts:capture-node capture)))
                              (ts:query-captures query root))))))

(test byte-offset-point-utf-16
  (let ((source (format nil "aé~%𝄞b")))
    (dolist (encoding '(:utf-16le :utf-16be))
      (is (point= (ts:byte-offset-point source 0 :encoding encoding) 0 0))
      (is (point= (ts:byte-offset-point source 4 :encoding encoding) 0 4))
      (is (point= (ts:byte-offset-point source 6 :encoding encoding) 1 0))
      (is (point= (ts:byte-offset-point source 10 :encoding encoding) 1 4))
      (is (point= (ts:byte-offset-point source 99 :encoding encoding) 1 6))))
  ;; A byte with the value 10 inside another character is not a newline.
  (is (point= (ts:byte-offset-point (string (code-char #x0A0A)) 2
                                    :encoding :utf-16le)
              0 2)))

;;; ---------------------------------------------------------------------------
;;; Custom decoders

(defun latin-1-decoder (octets start end)
  "Reads one Latin-1 character: every octet is a code point."
  (declare (ignore end))
  (values (aref octets start) 1))

(defun utf-32le-decoder (octets start end)
  "Reads one UTF-32 character, or reports the input as invalid."
  (if (< (- end start) 4)
      (values nil (- end start))
      (values (logior (aref octets start)
                      (ash (aref octets (+ start 1)) 8)
                      (ash (aref octets (+ start 2)) 16)
                      (ash (aref octets (+ start 3)) 24))
              4)))

(python-test custom-decoder-latin-1
  (let* ((source (format nil "é = 'ü'~%name = 1~%"))
         (tree (ts:parse-string *python* source
                                :encoding :latin-1 :decoder #'latin-1-decoder))
         (root (ts:tree-root-node tree))
         (string (find-node root "string")))
    (is (eq :latin-1 (ts:tree-encoding tree)))
    (is (not (ts:node-has-error-p root)))
    (is (string= (ts:node-string (root source)) (ts:node-string root)))
    ;; One byte per character.
    (is (= (length source) (ts:node-end-byte root)))
    (is (= 4 (ts:node-start-byte string)))
    (is (= 7 (ts:node-end-byte string)))
    (is (string= "'ü'" (ts:node-text string)))
    (is (string= "é" (ts:node-text (find-node root "identifier"))))
    ;; Read as UTF-8, the same bytes are not valid Python.
    (is (ts:node-has-error-p
         (ts:tree-root-node
          (ts:parse-octets *python*
                           (babel:string-to-octets source :encoding :latin-1)))))
    ;; Predicates see the decoded text.
    (is (= 1 (length (ts:query-captures
                      (ts:make-query *python* "((identifier) @id (#eq? @id \"é\"))")
                      root))))))

(python-test custom-decoder-utf-32
  (let* ((source (format nil "é = '𝄞'~%name = 1~%"))
         (octets (babel:string-to-octets source :encoding :utf-32le))
         (expected (ts:node-string (root source))))
    (let* ((tree (ts:parse-octets *python* octets :encoding :utf-32le
                                                  :decoder #'utf-32le-decoder))
           (root (ts:tree-root-node tree))
           (string (find-node root "string")))
      (is (string= expected (ts:node-string root)))
      (is (= (* 4 (length source)) (ts:node-end-byte root)))
      (is (= 16 (ts:node-start-byte string)))
      (is (= 28 (ts:node-end-byte string)))
      (is (string= "'𝄞'" (ts:node-text string))))
    ;; From a file, and from a reader in chunks that split characters.
    (uiop:with-temporary-file (:pathname path :stream stream :type "py"
                               :element-type '(unsigned-byte 8))
      (write-sequence octets stream)
      (finish-output stream)
      :close-stream
      (is (string= expected
                   (ts:node-string
                    (ts:tree-root-node
                     (ts:parse-file *python* path :encoding :utf-32le
                                                  :decoder #'utf-32le-decoder))))))
    (dolist (size '(4 6 7 1000))
      (is (string= expected
                   (ts:node-string
                    (ts:tree-root-node
                     (ts:parse-input
                      *python*
                      (lambda (offset point)
                        (declare (ignore point))
                        (when (< offset (length octets))
                          (subseq octets offset (min (length octets)
                                                     (+ offset size)))))
                      :encoding :utf-32le :decoder #'utf-32le-decoder))))))
    ;; A reader may return strings, which are encoded for the decoder.
    (is (string= expected
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-input *python*
                                   (lambda (offset point)
                                     (declare (ignore point))
                                     (when (zerop offset) source))
                                   :encoding :utf-32le
                                   :decoder 'utf-32le-decoder)))))
    ;; With a progress function as well.
    (is (string= expected
                 (ts:node-string
                  (ts:tree-root-node
                   (ts:parse-octets *python* octets
                                    :encoding :utf-32le
                                    :decoder #'utf-32le-decoder
                                    :progress (constantly nil))))))))

(python-test custom-decoder-misbehaving
  ;; Invalid input shows up as a syntax error, not as a crash.
  (let ((tree (ts:parse-string *python* "x = 1"
                               :encoding :latin-1
                               :decoder (lambda (octets start end)
                                          (declare (ignore end))
                                          (if (= start 2)
                                              (values nil 1)
                                              (values (aref octets start) 1))))))
    (is (ts:node-has-error-p (ts:tree-root-node tree))))
  ;; Nonsense return values are tolerated.
  (is (typep (ts:parse-string *python* "x = 1" :encoding :latin-1
                                               :decoder (constantly :junk))
             'ts:tree))
  (is (typep (ts:parse-string *python* "x = 1"
                              :encoding :latin-1
                              :decoder (lambda (octets start end)
                                         (declare (ignore end))
                                         (values (aref octets start) 99)))
             'ts:tree))
  ;; An error is signalled to the caller, and the parser stays usable.
  (let ((parser (ts:make-parser *python*)))
    (signals division-by-zero
      (ts:parse-string parser "x = 1" :encoding :latin-1
                                      :decoder (lambda (octets start end)
                                                 (declare (ignore octets start end))
                                                 (error 'division-by-zero))))
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass"))))))
  ;; An encoding tree-sitter does not know needs a decoder.
  (signals error (ts:parse-string *python* "x = 1" :encoding :latin-1))
  (signals error (ts:parse-input *python* (constantly nil) :encoding :latin-1)))

;;; ---------------------------------------------------------------------------
;;; Logging

(python-test parser-logger
  (let ((parser (ts:make-parser *python*))
        (messages '()))
    (is (null (ts:parser-logger parser)))
    (flet ((logger (type message) (push (cons type message) messages)))
      (setf (ts:parser-logger parser) #'logger)
      (is (eq #'logger (ts:parser-logger parser)))
      (ts:parse-string parser "x = 1")
      (is (plusp (length messages)))
      (is (every (lambda (entry)
                   (and (member (car entry) '(:parse :lex))
                        (stringp (cdr entry))))
                 messages))
      (is (find :parse messages :key #'car))
      (is (find :lex messages :key #'car))
      (is (find-if (lambda (entry) (search "identifier" (cdr entry))) messages))
      ;; It also logs parses that go through a reader function.
      (setf messages '())
      (ts:parse-input parser (chunk-reader "y = 2" 2))
      (is (plusp (length messages)))
      ;; Switched off, it is silent.
      (setf (ts:parser-logger parser) nil)
      (is (null (ts:parser-logger parser)))
      (setf messages '())
      (ts:parse-string parser "x = 1")
      (is (null messages)))))

(python-test parser-logger-is-per-parser
  (let ((loud (ts:make-parser *python*))
        (quiet (ts:make-parser *python*))
        (count 0))
    (setf (ts:parser-logger loud) (lambda (type message)
                                    (declare (ignore type message))
                                    (incf count)))
    (ts:parse-string quiet "x = 1")
    (is (zerop count))
    (ts:parse-string loud "x = 1")
    (is (plusp count))
    ;; A freed parser forgets its logger.
    (ts:free loud)
    (signals ts:use-after-free (ts:parser-logger loud))))

(python-test parser-logger-error
  (let ((parser (ts:make-parser *python*))
        (calls 0))
    (setf (ts:parser-logger parser) (lambda (type message)
                                      (declare (ignore type message))
                                      (when (>= (incf calls) 3)
                                        (error 'division-by-zero))))
    (signals division-by-zero (ts:parse-string parser "x = 1"))
    ;; The function was silenced after the error, for that parse only.
    (is (= 3 calls))
    (signals division-by-zero (ts:parse-input parser (chunk-reader "x = 1" 2)))
    (is (= 4 calls))
    (setf (ts:parser-logger parser) nil)
    (is (string= "(module (pass_statement))"
                 (ts:node-string (ts:tree-root-node (ts:parse-string parser "pass")))))))

;;; ---------------------------------------------------------------------------
;;; Parse states and lookahead

(python-test lookahead
  (let* ((state (ts:node-parse-state (find-node (root) "identifier")))
         (names (ts:lookahead-symbol-names *python* state)))
    (is (consp names))
    (is (every #'stringp names))
    (let ((iterator (ts:make-lookahead-iterator *python* state))
          (seen '()))
      (is (eq *python* (ts:lookahead-iterator-language iterator)))
      (loop while (ts:lookahead-iterator-next iterator)
            do (let ((symbol (ts:lookahead-iterator-symbol iterator)))
                 (is (string= (ts:lookahead-iterator-symbol-name iterator)
                              (ts:language-symbol-name *python* symbol)))
                 (push (ts:lookahead-iterator-symbol-name iterator) seen)))
      (is (equal names (reverse seen)))
      ;; Reset and go round again.
      (is (eq iterator (ts:lookahead-iterator-reset iterator state)))
      (is (ts:lookahead-iterator-next iterator))
      (is (string= (first names) (ts:lookahead-iterator-symbol-name iterator)))
      (signals ts:invalid-parse-state
        (ts:lookahead-iterator-reset iterator 65535))
      (ts:free iterator)
      (signals ts:use-after-free (ts:lookahead-iterator-next iterator)))))

(python-test lookahead-after-keyword
  ;; After `def' the grammar wants a name.
  (let* ((def (ts:node-child (ts:node-child (root) 0) 0))
         (names (ts:lookahead-symbol-names *python* (ts:node-next-parse-state def))))
    (is (string= "def" (ts:node-type def)))
    (is (member "identifier" names :test #'string=))
    (is (not (member "def" names :test #'string=)))))

(python-test parse-states
  (signals ts:invalid-parse-state
    (ts:make-lookahead-iterator *python* 65535))
  (signals ts:invalid-parse-state
    (ts:lookahead-symbol-names *python* (ts:language-state-count *python*)))
  (let* ((def (ts:node-child (ts:node-child (root) 0) 0)))
    (is (= (ts:node-next-parse-state def)
           (ts:language-next-state *python* (ts:node-parse-state def)
                                   (ts:node-symbol def))))))

;;; ---------------------------------------------------------------------------
;;; Nodes

(python-test node-kinds
  (let* ((root (root))
         (function (ts:node-child root 0))
         (def (ts:node-child function 0))
         (comment (ts:node-child root 2)))
    (is (string= "function_definition" (ts:node-type function)))
    (is (string= "function_definition" (ts:node-grammar-type function)))
    (is (= (ts:node-symbol function)
           (ts:language-symbol-id *python* "function_definition")))
    (is (eq *python* (ts:node-language function)))
    (is (ts:node-named-p function))
    (is (string= "def" (ts:node-type def)))
    (is (not (ts:node-named-p def)))
    (is (string= "comment" (ts:node-type comment)))
    (is (ts:node-extra-p comment))
    (is (not (ts:node-extra-p function)))
    (is (not (ts:node-missing-p function)))
    (is (not (ts:node-error-p function)))
    (is (not (ts:node-has-changes-p function)))
    (is (integerp (ts:node-parse-state function)))
    (is (integerp (ts:node-next-parse-state function)))))

(python-test node-positions
  (let* ((function (ts:node-child (root) 0))
         (name (ts:node-child-by-field-name function "name"))
         (range (ts:node-range name)))
    (is (= 4 (ts:node-start-byte name)))
    (is (= 7 (ts:node-end-byte name)))
    (is (point= (ts:node-start-point name) 0 4))
    (is (point= (ts:node-end-point name) 0 7))
    (is (point= (ts:node-end-point function) 1 16))
    (is (= 4 (ts:range-start-byte range)))
    (is (= 7 (ts:range-end-byte range)))
    (is (point= (ts:range-start-point range) 0 4))
    (is (string= "add" (ts:node-text name)))))

(python-test node-navigation
  (let* ((root (root))
         (function (ts:node-child root 0))
         (statement (ts:node-child root 1))
         (name (ts:node-child-by-field-name function :|name|)))
    (is (null (ts:node-parent root)))
    (is (ts:node-eq root (ts:node-parent function)))
    (is (ts:node-eq function (ts:node-parent name)))
    (is (not (ts:node-eq function statement)))
    (is (null (ts:node-child root 99)))
    (is (null (ts:node-child-by-field-name function "no_such_field")))
    (is (ts:node-eq name (ts:node-child-by-field-id
                          function (ts:language-field-id *python* "name"))))
    (is (string= "name" (ts:node-field-name-for-child function 1)))
    (is (null (ts:node-field-name-for-child function 0)))
    (is (string= "name" (ts:node-field-name-for-named-child function 0)))
    ;; siblings
    (is (ts:node-eq statement (ts:node-next-sibling function)))
    (is (ts:node-eq function (ts:node-prev-sibling statement)))
    (is (null (ts:node-prev-sibling function)))
    (is (string= "parameters" (ts:node-type (ts:node-next-named-sibling name))))
    (is (null (ts:node-prev-named-sibling name)))
    (is (string= "def" (ts:node-type (ts:node-prev-sibling name))))
    ;; children
    (is (= 5 (ts:node-child-count function)))
    (is (= 3 (ts:node-named-child-count function)))
    (is (equal '("def" "identifier" "parameters" ":" "block")
               (mapcar #'ts:node-type (ts:node-children function))))
    (is (equal '("identifier" "parameters" "block")
               (mapcar #'ts:node-type (ts:node-named-children function))))
    (is (ts:node-eq name (ts:node-named-child function 0)))
    (is (ts:node-eq function (ts:node-child-with-descendant root name)))
    (let ((types '()))
      (ts:do-children (child function :named t)
        (push (ts:node-type child) types))
      (is (equal '("block" "parameters" "identifier") types)))))

(python-test node-descendants
  (let* ((root (root))
         (function (ts:node-child root 0)))
    (is (= (ts:node-descendant-count root)
           (let ((count 0))
             (ts:do-tree (node root) (incf count))
             count)))
    (is (string= "add" (ts:node-text (ts:node-descendant-for-byte-range root 4 7))))
    (is (string= "identifier"
                 (ts:node-type (ts:node-named-descendant-for-byte-range root 5 5))))
    (is (string= "add"
                 (ts:node-text (ts:node-descendant-for-point-range
                                root (ts:make-point 0 4) (ts:make-point 0 7)))))
    (is (string= "return a + b"
                 (ts:node-text (ts:node-named-descendant-for-point-range
                                root (ts:make-point 1 4) (ts:make-point 1 16)))))
    (is (ts:node-eq function (ts:node-first-child-for-byte root 0)))
    (is (string= "expression_statement"
                 (ts:node-type (ts:node-first-named-child-for-byte root 35))))))

(python-test node-printing
  (is (string= "(module (expression_statement (assignment left: (identifier) right: (integer))))"
               (ts:node-string (root "x = 1"))))
  (is (equal '(:module
               (:expression-statement
                (:assignment :left (:identifier) :right (:integer))))
             (ts:node-sexp (root "x = 1"))))
  (is (equal '(:module
               (:expression-statement
                (:assignment :left (:identifier "x") :right (:integer "1"))))
             (ts:node-sexp (root "x = 1") :text t)))
  (is (search "module [0, 0] - [0, 5]"
              (princ-to-string (root "x = 1")))))

(python-test tree-walk
  (let ((named '()) (depths '()))
    (ts:do-tree (node (root "x = 1") :named t :depth depth)
      (push (ts:node-type node) named)
      (push depth depths))
    (is (equal '("module" "expression_statement" "assignment" "identifier" "integer")
               (reverse named)))
    (is (equal '(0 1 2 3 3) (reverse depths))))
  (let ((all '()))
    (ts:map-tree (lambda (node depth)
                   (declare (ignore depth))
                   (push (ts:node-type node) all))
                 (root "x = 1"))
    (is (equal '("module" "expression_statement" "assignment" "identifier" "=" "integer")
               (reverse all))))
  ;; A walk stays inside the node it started on.
  (let ((count 0))
    (ts:do-tree (node (find-node (root) "parameters") :named t)
      (incf count))
    (is (= 3 count))))

;;; ---------------------------------------------------------------------------
;;; Tree cursors

(python-test cursor-movement
  (let* ((root (root))
         (cursor (ts:make-cursor root)))
    (is (ts:node-eq root (ts:cursor-node cursor)))
    (is (= 0 (ts:cursor-depth cursor)))
    (is (not (ts:cursor-goto-parent cursor)))
    (is (not (ts:cursor-goto-next-sibling cursor)))
    (is (ts:cursor-goto-first-child cursor))
    (is (string= "function_definition" (ts:node-type (ts:cursor-node cursor))))
    (is (null (ts:cursor-field-name cursor)))
    (is (null (ts:cursor-field-id cursor)))
    (is (ts:cursor-goto-first-child cursor))
    (is (ts:cursor-goto-next-sibling cursor))
    (is (string= "name" (ts:cursor-field-name cursor)))
    (is (= (ts:language-field-id *python* "name") (ts:cursor-field-id cursor)))
    (is (= 2 (ts:cursor-depth cursor)))
    (is (ts:cursor-goto-previous-sibling cursor))
    (is (string= "def" (ts:node-type (ts:cursor-node cursor))))
    (is (not (ts:cursor-goto-previous-sibling cursor)))
    (is (ts:cursor-goto-parent cursor))
    (is (ts:cursor-goto-last-child cursor))
    (is (string= "block" (ts:node-type (ts:cursor-node cursor))))
    (is (ts:cursor-goto-parent cursor))
    (is (ts:cursor-goto-parent cursor))
    (is (ts:node-eq root (ts:cursor-node cursor)))))

(python-test cursor-jumps
  (let* ((root (root))
         (cursor (ts:make-cursor root)))
    (is (= 1 (ts:cursor-goto-first-child-for-byte cursor 35)))
    (is (string= "expression_statement" (ts:node-type (ts:cursor-node cursor))))
    (ts:cursor-reset cursor root)
    (is (= 0 (ts:cursor-goto-first-child-for-point cursor (ts:make-point 1 4))))
    (is (string= "function_definition" (ts:node-type (ts:cursor-node cursor))))
    (ts:cursor-reset cursor root)
    (is (null (ts:cursor-goto-first-child-for-byte cursor 10000)))
    (ts:cursor-goto-descendant cursor 2)
    (is (= 2 (ts:cursor-descendant-index cursor)))
    (is (string= "def" (ts:node-type (ts:cursor-node cursor))))
    (let ((copy (ts:cursor-copy cursor)))
      (is (ts:node-eq (ts:cursor-node cursor) (ts:cursor-node copy)))
      (ts:cursor-goto-next-sibling copy)
      (is (not (ts:node-eq (ts:cursor-node cursor) (ts:cursor-node copy))))
      (ts:free copy)
      (signals ts:use-after-free (ts:cursor-node copy)))))

(python-test cursor-reset-to
  (let* ((root (root))
         (a (ts:make-cursor root))
         (b (ts:make-cursor (ts:node-child root 1))))
    (ts:cursor-goto-first-child a)
    (ts:cursor-goto-first-child a)
    (ts:cursor-goto-next-sibling a)
    (is (eq b (ts:cursor-reset-to b a)))
    (is (ts:node-eq (ts:cursor-node a) (ts:cursor-node b)))
    (is (string= "name" (ts:cursor-field-name b)))
    (is (= 2 (ts:cursor-depth b)))
    ;; B now walks the tree that A started on, independently of A.
    (is (ts:cursor-goto-parent b))
    (is (ts:cursor-goto-parent b))
    (is (ts:node-eq root (ts:cursor-node b)))
    (is (string= "identifier" (ts:node-type (ts:cursor-node a))))))

;;; ---------------------------------------------------------------------------
;;; Trees: offsets and drawings

(python-test root-node-with-offset
  (let* ((tree (parse "x = 1"))
         (plain (ts:tree-root-node tree))
         (shifted (ts:tree-root-node-with-offset tree 100 (ts:make-point 7 4)))
         (name (find-node shifted "identifier")))
    (is (string= (ts:node-string plain) (ts:node-string shifted)))
    (is (= 100 (ts:node-start-byte shifted)))
    (is (= 105 (ts:node-end-byte shifted)))
    (is (point= (ts:node-start-point shifted) 7 4))
    (is (point= (ts:node-end-point shifted) 7 9))
    (is (= 100 (ts:node-start-byte name)))
    (is (= 101 (ts:node-end-byte name)))
    (is (point= (ts:node-end-point name) 7 5))
    (is (eq tree (ts:node-tree name)))))

(python-test dot-graphs
  (let ((graph (ts:tree-dot-graph (parse "x = 1"))))
    (is (stringp graph))
    (is (search "digraph" graph))
    (is (search "identifier" graph))
    (is (search "assignment" graph)))
  (uiop:with-temporary-file (:pathname path :type "dot")
    (is (equal path (ts:tree-dot-graph (parse "x = 1") path)))
    (is (search "digraph" (uiop:read-file-string path))))
  (signals file-error
    (ts:tree-dot-graph (parse "x = 1") "/nonexistent-directory/tree.dot"))
  ;; A parser logs its work while the option is on, and stops when it is off.
  (uiop:with-temporary-file (:pathname path :type "dot")
    (let ((parser (ts:make-parser *python*)))
      (is (equal path (ts:parser-print-dot-graphs parser path)))
      (ts:parse-string parser "x = 1")
      (is (null (ts:parser-print-dot-graphs parser nil)))
      (let ((logged (uiop:read-file-string path)))
        (is (search "digraph" logged))
        (ts:parse-string parser "y = 2")
        (is (string= logged (uiop:read-file-string path))))
      (ts:free parser))))

;;; ---------------------------------------------------------------------------
;;; Editing and incremental parsing

(python-test incremental-parse
  (let* ((old-source "x = 1")
         (new-source "x = 10 + y")
         (tree (parse old-source))
         (old-root (ts:tree-root-node tree)))
    (ts:tree-edit tree (ts:make-input-edit
                        :start-byte 5 :old-end-byte 5 :new-end-byte 10
                        :start-point (ts:byte-offset-point old-source 5)
                        :old-end-point (ts:byte-offset-point old-source 5)
                        :new-end-point (ts:byte-offset-point new-source 10)))
    (is (ts:node-has-changes-p (ts:tree-root-node tree)))
    ;; The old text no longer describes the edited tree.
    (signals ts:missing-source (ts:node-text old-root))
    (let* ((new-tree (ts:parse-string *python* new-source :old-tree tree))
           (new-root (ts:tree-root-node new-tree)))
      (is (not (ts:node-has-error-p new-root)))
      (is (string= "10 + y" (ts:node-text (find-node new-root "binary_operator"))))
      (is (string= (ts:node-string new-root) (ts:node-string (root new-source))))
      (let ((changes (ts:tree-changed-ranges tree new-tree)))
        (is (consp changes))
        (is (every #'ts:range-p changes))
        (is (<= (ts:range-start-byte (first changes)) 5))
        (is (= 10 (ts:range-end-byte (first (last changes)))))))))

(test byte-offset-point
  (is (point= (ts:byte-offset-point "abc" 0) 0 0))
  (is (point= (ts:byte-offset-point "abc" 2) 0 2))
  (is (point= (ts:byte-offset-point (format nil "ab~%cd") 3) 1 0))
  (is (point= (ts:byte-offset-point (format nil "ab~%cd~%") 6) 2 0))
  ;; Columns are bytes, and offsets past the end are clamped.
  (is (point= (ts:byte-offset-point "éa" 2) 0 2))
  (is (point= (ts:byte-offset-point "abc" 99) 0 3)))

(python-test node-edit
  ;; A node held across an edit is brought up to date with NODE-EDIT.
  (let* ((source "a = 1; bb = 2")
         (tree (parse source))
         (later (find-node (ts:node-named-child (ts:tree-root-node tree) 1) "identifier"))
         (earlier (find-node (ts:tree-root-node tree) "identifier"))
         ;; Insert "long_" at the very start.
         (edit (ts:make-input-edit :start-byte 0 :old-end-byte 0 :new-end-byte 5
                                   :start-point (ts:make-point 0 0)
                                   :old-end-point (ts:make-point 0 0)
                                   :new-end-point (ts:make-point 0 5))))
    (is (= 7 (ts:node-start-byte later)))
    (ts:tree-edit tree edit)
    (is (eq later (ts:node-edit later edit)))
    (is (= 12 (ts:node-start-byte later)))
    (is (= 14 (ts:node-end-byte later)))
    (is (point= (ts:node-start-point later) 0 12))
    (is (string= "identifier" (ts:node-type later)))
    ;; Text inserted right before a node moves that node too.
    (ts:node-edit earlier edit)
    (is (= 5 (ts:node-start-byte earlier)))
    (is (= 6 (ts:node-end-byte earlier)))))

;;; ---------------------------------------------------------------------------
;;; Lifetime

(test point-and-range-edit
  ;; Five bytes are inserted at byte 4 of the first line.
  (let ((edit (ts:make-input-edit :start-byte 4 :old-end-byte 4 :new-end-byte 9
                                  :start-point (ts:make-point 0 4)
                                  :old-end-point (ts:make-point 0 4)
                                  :new-end-point (ts:make-point 0 9))))
    ;; A position after the edit on the same line moves along.
    (let ((point (ts:make-point 0 10)))
      (multiple-value-bind (new-point new-byte) (ts:point-edit point 10 edit)
        (is (point= new-point 0 15))
        (is (= 15 new-byte))
        (is (point= point 0 10))))      ; the argument is left alone
    ;; One on a later line keeps its column.
    (multiple-value-bind (new-point new-byte)
        (ts:point-edit (ts:make-point 2 3) 40 edit)
      (is (point= new-point 2 3))
      (is (= 45 new-byte)))
    ;; One before the edit does not move.
    (multiple-value-bind (new-point new-byte)
        (ts:point-edit (ts:make-point 0 2) 2 edit)
      (is (point= new-point 0 2))
      (is (= 2 new-byte)))
    (let* ((range (ts:make-range :start-point (ts:make-point 0 6)
                                 :end-point (ts:make-point 1 2)
                                 :start-byte 6 :end-byte 20))
           (edited (ts:range-edit range edit)))
      (is (= 11 (ts:range-start-byte edited)))
      (is (= 25 (ts:range-end-byte edited)))
      (is (point= (ts:range-start-point edited) 0 11))
      (is (point= (ts:range-end-point edited) 1 2))
      (is (= 6 (ts:range-start-byte range)))
      ;; A range that the insertion falls inside grows.
      (let ((around (ts:range-edit (ts:make-range :start-point (ts:make-point 0 0)
                                                  :end-point (ts:make-point 0 8)
                                                  :start-byte 0 :end-byte 8)
                                   edit)))
        (is (= 0 (ts:range-start-byte around)))
        (is (= 13 (ts:range-end-byte around)))
        (is (point= (ts:range-end-point around) 0 13)))))
  ;; A deletion that swallows a position pulls it back to the edit.
  (let ((edit (ts:make-input-edit :start-byte 4 :old-end-byte 12 :new-end-byte 4
                                  :start-point (ts:make-point 0 4)
                                  :old-end-point (ts:make-point 0 12)
                                  :new-end-point (ts:make-point 0 4))))
    (multiple-value-bind (new-point new-byte)
        (ts:point-edit (ts:make-point 0 8) 8 edit)
      (is (point= new-point 0 4))
      (is (= 4 new-byte)))))

(python-test tree-copy-and-free
  (let* ((tree (parse "x = 1"))
         (copy (ts:tree-copy tree))
         (node (ts:tree-root-node tree)))
    (ts:free tree)
    (ts:free tree)                      ; freeing twice is harmless
    (signals ts:use-after-free (ts:tree-root-node tree))
    (signals ts:use-after-free (ts:node-type node))
    (signals ts:use-after-free (ts:node-child node 0))
    (is (search "detached" (princ-to-string node)))
    (is (string= "x = 1" (ts:node-text (ts:tree-root-node copy))))))

(python-test with-freeing
  (let (escaped)
    (ts:with-freeing ((parser (ts:make-parser *python*))
                      (tree (ts:parse-string parser "pass")))
      (setf escaped tree)
      (is (string= "module" (ts:node-type (ts:tree-root-node tree)))))
    (signals ts:use-after-free (ts:tree-root-node escaped))))

(python-test nodes-keep-their-tree-alive
  (let ((nodes (loop repeat 50
                     collect (ts:node-child (root "alpha = beta") 0))))
    (tg:gc :full t)
    (is (every (lambda (node) (string= "alpha = beta" (ts:node-text node)))
               nodes))))

;;; ---------------------------------------------------------------------------
;;; Queries

(defparameter *query-source*
  "(function_definition name: (identifier) @function)
(call function: (identifier) @callee arguments: (argument_list (_) @argument))
(comment) @comment")

(defun capture-texts (captures)
  (mapcar (lambda (capture)
            (list (ts:capture-name capture)
                  (ts:node-text (ts:capture-node capture))))
          captures))

(python-test query-inspection
  (let ((query (ts:make-query *python* *query-source*)))
    (is (eq *python* (ts:query-language query)))
    (is (= 3 (ts:query-pattern-count query)))
    (is (= 4 (ts:query-capture-count query)))
    (is (equal '("function" "callee" "argument" "comment")
               (ts:query-capture-names query)))
    (is (string= "callee" (ts:query-capture-name query 1)))
    (is (eq :one (ts:query-capture-quantifier query 0 0)))
    (is (eq :zero (ts:query-capture-quantifier query 0 1)))
    (is (= 0 (ts:query-pattern-start-byte query 0)))
    (is (< (ts:query-pattern-start-byte query 1) (ts:query-pattern-end-byte query 1)))
    (is (ts:query-pattern-rooted-p query 0))
    (is (not (ts:query-pattern-non-local-p query 0)))
    (is (null (ts:query-predicates query 0)))))

(python-test query-matches
  (let* ((query (ts:make-query *python* *query-source*))
         (matches (ts:query-matches query (root))))
    (is (equal '(0 1 1 2) (mapcar #'ts:match-pattern-index matches)))
    (is (equal '(("function" "add"))
               (capture-texts (ts:match-captures (first matches)))))
    (is (equal '(("callee" "add") ("argument" "1"))
               (capture-texts (ts:match-captures (second matches)))))
    (is (string= "add" (ts:node-text (ts:match-capture (second matches) "callee"))))
    (is (null (ts:match-capture (second matches) "function")))
    (is (equal '("2") (mapcar #'ts:node-text
                              (ts:match-capture-all (third matches) "argument"))))
    (let ((count 0))
      (ts:do-query-matches (match query (root))
        (incf count)
        (when (= count 2) (return)))
      (is (= 2 count)))))

(python-test query-captures
  (let ((query (ts:make-query *python* *query-source*)))
    ;; The call pattern matches once per argument, so @callee comes up twice.
    (is (equal '(("function" "add") ("callee" "add") ("callee" "add")
                 ("argument" "1") ("argument" "2") ("comment" "# sum"))
               (capture-texts (ts:query-captures query (root)))))))

(python-test query-ranges
  (let ((query (ts:make-query *python* "(identifier) @id"))
        (root (root)))
    (is (= 7 (length (ts:query-captures query root))))
    (is (equal '(("id" "total") ("id" "add"))
               (capture-texts (ts:query-captures query root :start-byte 32))))
    (is (equal '(("id" "add") ("id" "a") ("id" "b"))
               (capture-texts (ts:query-captures query root :end-byte 13))))
    (is (equal '(("id" "a") ("id" "b"))
               (capture-texts
                (ts:query-captures query root
                                   :start-point (ts:make-point 1 0)
                                   :end-point (ts:make-point 2 0)))))
    (is (null (ts:query-matches query root :max-start-depth 0)))))

(python-test query-containing-ranges
  ;; *source* is:  def add(a, b):\n    return a + b\n\ntotal = add(1, 2)  # sum
  (let ((query (ts:make-query *python* "(function_definition) @f (call) @c (identifier) @id"))
        (root (root)))
    (flet ((names (&rest options)
             (mapcar #'ts:capture-name (apply #'ts:query-captures query root options))))
      ;; The function definition spans bytes 0 to 31.  An ordinary range
      ;; reports it when any part overlaps; a containing range only when all
      ;; of it is inside.
      (is (equal '("f" "id" "id" "id" "id" "id") (names :end-byte 31)))
      (is (equal '("f" "id") (names :start-byte 4 :end-byte 7)))
      (is (equal '("id") (names :containing-start-byte 4 :containing-end-byte 7)))
      (is (equal '("f" "id" "id" "id" "id" "id")
                 (names :containing-start-byte 0 :containing-end-byte 31)))
      (is (equal '("id" "id" "id" "id" "id")
                 (names :containing-start-byte 1 :containing-end-byte 31)))
      ;; Only a start: everything from there to the end.
      (is (equal '("id" "c" "id") (names :containing-start-byte 32)))
      ;; Points work the same way.
      (is (equal '("id" "id")
                 (names :containing-start-point (ts:make-point 1 0)
                        :containing-end-point (ts:make-point 2 0))))
      (is (equal '("f" "id" "id")
                 (names :start-point (ts:make-point 1 0)
                        :end-point (ts:make-point 2 0))))
      ;; Both kinds together: what touches line 1, if it fits in lines 1-2.
      (is (equal '("id" "id")
                 (names :start-point (ts:make-point 1 0)
                        :end-point (ts:make-point 2 0)
                        :containing-start-point (ts:make-point 1 0)
                        :containing-end-point (ts:make-point 3 0)))))
    ;; The setting does not leak into a cursor's next query.
    (let ((cursor (ts:make-query-cursor)))
      (ts:query-cursor-exec cursor query root
                            :containing-start-byte 4 :containing-end-byte 7)
      (is (= 1 (loop while (ts:query-cursor-next-match cursor) count t)))
      (ts:query-cursor-exec cursor query root)
      (is (= 9 (loop while (ts:query-cursor-next-match cursor) count t))))
    (is (= 1 (length (ts:query-matches query root :containing-start-byte 4
                                                  :containing-end-byte 7))))))

(python-test query-predicates
  (flet ((ids (pattern &optional (source "alpha = 1; Beta = 2; alpha = Beta"))
           (mapcar #'second
                   (capture-texts
                    (ts:query-captures (ts:make-query *python* pattern)
                                       (root source))))))
    (is (equal '("alpha" "Beta" "alpha" "Beta") (ids "(identifier) @id")))
    (is (equal '("alpha" "alpha") (ids "((identifier) @id (#eq? @id \"alpha\"))")))
    (is (equal '("Beta" "Beta") (ids "((identifier) @id (#not-eq? @id \"alpha\"))")))
    (is (equal '("Beta" "Beta") (ids "((identifier) @id (#match? @id \"^[A-Z]\"))")))
    (is (equal '("alpha" "alpha")
               (ids "((identifier) @id (#not-match? @id \"^[A-Z]\"))")))
    (is (equal '("alpha" "Beta" "alpha" "Beta")
               (ids "((identifier) @id (#any-of? @id \"alpha\" \"Beta\"))")))
    (is (equal '("alpha" "alpha")
               (ids "((identifier) @id (#not-any-of? @id \"Beta\" \"gamma\"))")))
    ;; Comparing two captures with each other.
    (is (equal '("x" "x")
               (ids "((assignment left: (identifier) @id right: (identifier) @id2)
                      (#eq? @id @id2))"
                    "x = y; x = x")))
    ;; Unknown predicates and directives accept every match.
    (is (equal '("alpha" "Beta" "alpha" "Beta")
               (ids "((identifier) @id (#set! kind \"name\"))"))))
  (let ((query (ts:make-query *python* "((identifier) @id (#eq? @id \"alpha\"))")))
    (is (equal '(("eq?" (:capture "id") "alpha")) (ts:query-predicates query 0)))
    ;; Predicates can be switched off.
    (is (= 2 (length (ts:query-matches query (root "alpha = Beta") :predicates nil))))
    (is (= 1 (length (ts:query-matches query (root "alpha = Beta")))))))

(python-test query-progress
  (let* ((root (root *long-source*))
         (query (ts:make-query *python* "(identifier) @id"))
         (everything (ts:query-captures query root)))
    (is (= 14000 (length everything)))
    ;; A progress function that never cancels changes nothing.
    (let ((offsets '()))
      (multiple-value-bind (captures cancelled)
          (ts:query-captures query root :progress (lambda (offset)
                                                    (push offset offsets)
                                                    nil))
        (is (= 14000 (length captures)))
        (is (not cancelled))
        (is (plusp (length offsets)))
        (is (apply #'>= offsets))))
    (multiple-value-bind (matches cancelled)
        (ts:query-matches query root :progress (constantly nil))
      (is (= 14000 (length matches)))
      (is (not cancelled)))
    (is (not (nth-value 1 (ts:query-matches query root))))))

(python-test query-cancellation
  (let* ((root (root *long-source*))
         (query (ts:make-query *python* "(identifier) @id"))
         (stop (lambda (offset) (> offset 20000))))
    (multiple-value-bind (captures cancelled)
        (ts:query-captures query root :progress stop)
      (is (eq t cancelled))
      (is (< 0 (length captures) 14000))
      ;; What was found before the cancellation is what a full run finds first.
      (is (every (lambda (capture)
                   (< (ts:node-start-byte (ts:capture-node capture)) 40000))
                 captures)))
    (multiple-value-bind (matches cancelled)
        (ts:query-matches query root :progress stop)
      (is (eq t cancelled))
      (is (< 0 (length matches) 14000)))
    (let ((count 0))
      (is (eq t (ts:do-query-matches (match query root :progress stop)
                  (incf count))))
      (is (< 0 count 14000)))
    ;; The function is consulted every so often, not before every match, so
    ;; even an immediate cancellation lets a few matches through.
    (multiple-value-bind (matches cancelled)
        (ts:query-matches query root :progress (constantly t))
      (is (eq t cancelled))
      (is (< (length matches) 1000)))
    ;; The query is unaffected by an earlier cancellation.
    (is (= 14000 (length (ts:query-captures query root))))
    ;; An error in the progress function is signalled to the caller.
    (signals division-by-zero
      (ts:query-matches query root :progress (lambda (offset)
                                               (declare (ignore offset))
                                               (error 'division-by-zero))))
    ;; A query run from inside another query's body keeps its own progress.
    (let ((inner-total 0) (outer 0))
      (is (eq t (ts:do-query-matches (match query root :progress stop)
                  (when (< (incf outer) 3)
                    (incf inner-total
                          (length (ts:query-matches query (root "a = b"))))))))
      (is (= 4 inner-total)))))

(python-test query-cursor
  (let* ((root (root))
         (query (ts:make-query *python* "(identifier) @id"))
         (cursor (ts:make-query-cursor)))
    (is (null (ts:query-cursor-query cursor)))
    (signals error (ts:query-cursor-next-match cursor))
    (is (eq cursor (ts:query-cursor-exec cursor query root)))
    (is (eq query (ts:query-cursor-query cursor)))
    ;; Matches come one at a time.
    (let ((first (ts:query-cursor-next-match cursor))
          (second (ts:query-cursor-next-match cursor)))
      (is (ts:query-match-p first))
      (is (string= "add" (ts:node-text (ts:match-capture first "id"))))
      (is (string= "a" (ts:node-text (ts:match-capture second "id")))))
    (is (= 5 (loop while (ts:query-cursor-next-match cursor) count t)))
    (is (null (ts:query-cursor-next-match cursor)))
    (is (not (ts:query-cursor-cancelled-p cursor)))
    (is (not (ts:query-cursor-exceeded-match-limit-p cursor)))
    ;; The cursor can be reused, and a range does not carry over.
    (ts:query-cursor-exec cursor query root :start-byte 32)
    (is (= 2 (loop while (ts:query-cursor-next-match cursor) count t)))
    (ts:query-cursor-exec cursor query root)
    (multiple-value-bind (capture match) (ts:query-cursor-next-capture cursor)
      (is (string= "id" (ts:capture-name capture)))
      (is (string= "add" (ts:node-text (ts:capture-node capture))))
      (is (ts:query-match-p match))
      (is (eq capture (first (ts:match-captures match)))))
    (is (= 6 (loop while (ts:query-cursor-next-capture cursor) count t)))
    ;; Predicates are applied, or not.
    (let ((picky (ts:make-query *python* "((identifier) @id (#eq? @id \"total\"))")))
      (ts:query-cursor-exec cursor picky root)
      (is (string= "total" (ts:node-text
                            (ts:match-capture (ts:query-cursor-next-match cursor)
                                              "id"))))
      (is (null (ts:query-cursor-next-match cursor)))
      (ts:query-cursor-exec cursor picky root)
      (is (= 7 (loop while (ts:query-cursor-next-match cursor :predicates nil)
                     count t))))
    (ts:free cursor)
    (signals ts:use-after-free (ts:query-cursor-exec cursor query root))))

(python-test query-cursor-match-limit
  (let ((cursor (ts:make-query-cursor)))
    (is (= #xFFFFFFFF (ts:query-cursor-match-limit cursor)))
    (setf (ts:query-cursor-match-limit cursor) 32)
    (is (= 32 (ts:query-cursor-match-limit cursor))))
  ;; A pattern that keeps many matches in progress at once: every pair of an
  ;; element with some later element of one long list.
  (let* ((source (format nil "x = [~{~D~^, ~}]" (loop for i below 60 collect i)))
         (root (root source))
         (query (ts:make-query *python* "(list (integer) @a (integer) @b)")))
    (multiple-value-bind (matches cancelled exceeded) (ts:query-matches query root)
      (is (= (/ (* 60 59) 2) (length matches)))
      (is (not cancelled))
      (is (not exceeded)))
    (multiple-value-bind (matches cancelled exceeded)
        (ts:query-matches query root :match-limit 4)
      (is (< (length matches) (/ (* 60 59) 2)))
      (is (not cancelled))
      (is (eq t exceeded)))
    (is (eq t (nth-value 2 (ts:query-captures query root :match-limit 4))))
    (is (eq t (nth-value 1 (ts:do-query-matches (match query root :match-limit 4)))))
    (let ((cursor (ts:make-query-cursor)))
      (ts:query-cursor-exec cursor query root :match-limit 4)
      (loop while (ts:query-cursor-next-match cursor))
      (is (ts:query-cursor-exceeded-match-limit-p cursor)))))

(python-test query-cursor-remove-match
  ;; Dropping a match as soon as its first capture is seen suppresses the
  ;; rest of its captures.
  (let* ((root (root "f(1, 2)"))
         (query (ts:make-query
                 *python* "(call function: (_) @fn arguments: (argument_list (_) @first (_) @second))"))
         (cursor (ts:make-query-cursor)))
    (ts:query-cursor-exec cursor query root)
    (is (equal '("fn" "first" "second")
               (loop for capture = (ts:query-cursor-next-capture cursor)
                     while capture
                     collect (ts:capture-name capture))))
    (ts:query-cursor-exec cursor query root)
    (multiple-value-bind (capture match) (ts:query-cursor-next-capture cursor)
      (is (string= "fn" (ts:capture-name capture)))
      (is (eq cursor (ts:query-cursor-remove-match cursor match))))
    (is (null (ts:query-cursor-next-capture cursor)))
    ;; A match id works as well.
    (ts:query-cursor-exec cursor query root)
    (ts:query-cursor-remove-match
     cursor (ts:match-id (nth-value 1 (ts:query-cursor-next-capture cursor))))
    (is (null (ts:query-cursor-next-capture cursor)))))

(python-test query-cursor-progress
  (let* ((root (root *long-source*))
         (query (ts:make-query *python* "(identifier) @id"))
         (cursor (ts:make-query-cursor)))
    (ts:query-cursor-exec cursor query root
                          :progress (lambda (offset) (> offset 20000)))
    (is (< 0 (loop while (ts:query-cursor-next-match cursor) count t) 14000))
    (is (eq t (ts:query-cursor-cancelled-p cursor)))
    ;; A new run starts with a clean slate.
    (ts:query-cursor-exec cursor query root)
    (is (not (ts:query-cursor-cancelled-p cursor)))
    (is (= 14000 (loop while (ts:query-cursor-next-match cursor) count t)))
    (ts:query-cursor-exec cursor query root
                          :progress (lambda (offset)
                                      (declare (ignore offset))
                                      (error 'division-by-zero)))
    (signals division-by-zero
      (loop while (ts:query-cursor-next-match cursor)))))

(python-test query-guaranteed-step
  ;; Every function definition has a name, so once the pattern's first step
  ;; has matched, the step at the identifier is certain to match too.
  (let ((query (ts:make-query *python* "(function_definition name: (identifier) @name)")))
    (is (not (ts:query-pattern-guaranteed-at-step-p query 0)))
    (is (eq t (ts:query-pattern-guaranteed-at-step-p query 27))))
  ;; A call's function need not be an identifier, so nothing is certain here.
  (let ((query (ts:make-query *python* "(call function: (identifier) @f)")))
    (is (not (ts:query-pattern-guaranteed-at-step-p query 16)))))

(python-test query-copy
  (let* ((query (ts:make-query *python* "((identifier) @id (#eq? @id \"add\")) (comment) @c"))
         (copy (ts:query-copy query)))
    (is (not (eq query copy)))
    (is (eq *python* (ts:query-language copy)))
    (is (string= (ts:query-source query) (ts:query-source copy)))
    (is (= 2 (ts:query-pattern-count copy)))
    (is (equal (ts:query-capture-names query) (ts:query-capture-names copy)))
    (is (equal (ts:query-predicates query 0) (ts:query-predicates copy 0)))
    ;; The copy applies the same predicates.
    (is (equal '(("id" "add") ("id" "add") ("c" "# sum"))
               (capture-texts (ts:query-captures copy (root)))))
    ;; Changing one leaves the other alone.
    (ts:query-disable-pattern copy 1)
    (is (= 2 (length (ts:query-captures copy (root)))))
    (is (= 3 (length (ts:query-captures query (root)))))
    ;; The copy outlives the original.
    (ts:free query)
    (is (= 2 (length (ts:query-captures copy (root)))))))

(python-test query-properties
  (flet ((describe-properties (properties)
           (mapcar (lambda (property)
                     (list (ts:property-key property) (ts:property-value property)
                           (ts:property-capture property)
                           (ts:property-negated property)))
                   properties)))
    (let ((query (ts:make-query *python* "
((string) @injection.content
 (#set! injection.language \"regex\")
 (#set! injection.combined))
((identifier) @variable
 (#is-not? local)
 (#is? kind \"name\")
 (#eq? @variable \"x\"))
((comment) @c (#set! @c priority \"105\") (#is? @c documented))
(integer) @number")))
      (is (every #'ts:query-property-p (ts:query-property-settings query 0)))
      (is (equal '(("injection.language" "regex" nil nil)
                   ("injection.combined" nil nil nil))
                 (describe-properties (ts:query-property-settings query 0))))
      (is (null (ts:query-property-predicates query 0)))
      ;; Assertions, in the order written; ordinary predicates are left out.
      (is (null (ts:query-property-settings query 1)))
      (is (equal '(("local" nil nil t) ("kind" "name" nil nil))
                 (describe-properties (ts:query-property-predicates query 1))))
      ;; A property may be attached to a capture.
      (is (equal '(("priority" "105" "c" nil))
                 (describe-properties (ts:query-property-settings query 2))))
      (is (equal '(("documented" nil "c" nil))
                 (describe-properties (ts:query-property-predicates query 2))))
      ;; A pattern without any.
      (is (null (ts:query-property-settings query 3)))
      (is (null (ts:query-property-predicates query 3)))
      ;; They are still in the raw predicate list, and do not filter matches.
      (is (= 3 (length (ts:query-predicates query 1))))
      (is (equal '("x") (mapcar (lambda (capture)
                                  (ts:node-text (ts:capture-node capture)))
                                (ts:query-captures query (root "x = y")))))
      ;; A copy has the same properties.
      (is (equal (describe-properties (ts:query-property-settings query 0))
                 (describe-properties
                  (ts:query-property-settings (ts:query-copy query) 0))))))
  ;; The capture may come after the key.
  (let ((query (ts:make-query *python* "((comment) @c (#set! priority @c \"1\"))")))
    (let ((property (first (ts:query-property-settings query 0))))
      (is (string= "priority" (ts:property-key property)))
      (is (string= "1" (ts:property-value property)))
      (is (string= "c" (ts:property-capture property)))))
  ;; Malformed uses are reported when the properties are asked for.
  (dolist (source '("((comment) @c (#set!))"
                    "((comment) @c (#set! @c))"
                    "((comment) @c (#set! a b c))"
                    "((comment) @c (#is? @c @c local))"))
    (let ((query (ts:make-query *python* source)))
      (signals ts:query-syntax-error
        (ts:query-property-settings query 0)
        (ts:query-property-predicates query 0))))
  (let ((e (handler-case
               (ts:query-property-settings
                (ts:make-query *python* (format nil "(integer) @n~%((comment) @c (#set! a b c))"))
                1)
             (ts:query-syntax-error (e) e))))
    (is (eq :predicate (ts:query-error-kind e)))
    (is (= 13 (ts:query-error-offset e)))
    (is (search "#set! takes a key" (princ-to-string e)))))

(python-test query-custom-predicate
  (let ((ts:*predicate-handlers* (let ((table (make-hash-table :test 'equal)))
                                   (maphash (lambda (k v) (setf (gethash k table) v))
                                            ts:*predicate-handlers*)
                                   table)))
    (ts:define-predicate "longer-than?" (match capture length)
      (every (lambda (node) (> (length (ts:node-text node)) (parse-integer length)))
             (ts:match-capture-all match (second capture))))
    (is (equal '(("id" "total"))
               (capture-texts
                (ts:query-captures
                 (ts:make-query *python* "((identifier) @id (#longer-than? @id \"3\"))")
                 (root)))))))

(python-test query-disable
  (let ((query (ts:make-query *python* *query-source*)))
    (ts:query-disable-capture query "argument")
    (ts:query-disable-pattern query 2)
    (is (equal '(("function" "add") ("callee" "add"))
               (capture-texts (ts:query-captures query (root)))))))

(python-test query-errors
  (flet ((query-error (source)
           (handler-case (progn (ts:make-query *python* source) nil)
             (ts:query-syntax-error (e) e))))
    (let ((e (query-error "(function_definition name: (nope) @x)")))
      (is (eq :node-type (ts:query-error-kind e)))
      (is (= 28 (ts:query-error-offset e)))
      (is (search "nope" (princ-to-string e))))
    (is (eq :syntax (ts:query-error-kind (query-error "(identifier"))))
    (is (eq :field (ts:query-error-kind (query-error "(identifier nope: (_))"))))
    (is (eq :capture (ts:query-error-kind
                      (query-error "((identifier) @a (#eq? @b \"x\"))")))))
  (let ((query (ts:make-query *python* "(identifier) @id")))
    (ts:free query)
    (signals ts:use-after-free (ts:query-matches query (root)))))

;;; ---------------------------------------------------------------------------
;;; Locals: scopes, definitions and references

(defparameter *locals-query*
  "(function_definition) @local.scope
(lambda) @local.scope
(parameters (identifier) @local.definition.parameter)
(lambda_parameters (identifier) @local.definition.parameter)
(assignment left: (identifier) @local.definition.var
            right: (_) @local.definition-value)
(identifier) @local.reference")

(defparameter *locals-source*
  (format nil "~
import os
count = 1
def f(a):
    b = a + count
    return b + c + os
x = f(count)
print(x, a, later)
later = 2
y = y + 1
"))

(defun analyze (&optional (source *locals-source*) (query *locals-query*))
  (let ((root (root source)))
    (values (ts:analyze-locals (ts:make-query *python* query) root) root)))

(defun identifier-at (root row column)
  "The identifier that starts at ROW and COLUMN."
  (ts:node-descendant-for-point-range root (ts:make-point row column)
                                      (ts:make-point row (1+ column))))

(defun definition-position (definition)
  (and definition
       (let ((point (ts:node-start-point (ts:definition-node definition))))
         (list (ts:point-row point) (ts:point-column point)))))

(python-test locals-structure
  (multiple-value-bind (locals root) (analyze)
    (is (eq (ts:node-tree root) (ts:locals-tree locals)))
    ;; The module is a scope although the query does not say so.
    (is (equal '("module" "function_definition")
               (mapcar (lambda (scope) (ts:node-type (ts:scope-node scope)))
                       (ts:locals-scopes locals))))
    (let ((module (first (ts:locals-scopes locals)))
          (function (second (ts:locals-scopes locals))))
      (is (eq module (ts:locals-root-scope locals)))
      (is (null (ts:scope-parent module)))
      (is (eq module (ts:scope-parent function)))
      (is (ts:scope-inherits-p function))
      (is (equal '("count" "x" "later" "y")
                 (mapcar #'ts:definition-name (ts:scope-definitions module))))
      (is (equal '("a" "b")
                 (mapcar #'ts:definition-name (ts:scope-definitions function))))
      (is (every (lambda (definition) (eq function (ts:definition-scope definition)))
                 (ts:scope-definitions function))))
    (is (equal '("count" "a" "b" "x" "later" "y")
               (mapcar #'ts:definition-name (ts:locals-definitions locals))))
    (is (equal '("var" "parameter" "var" "var" "var" "var")
               (mapcar #'ts:definition-kind (ts:locals-definitions locals))))
    (is (every #'ts:local-definition-p (ts:locals-definitions locals)))
    (is (every #'ts:local-reference-p (ts:locals-references locals)))
    ;; Every identifier is a reference, in document order.
    (is (= 20 (length (ts:locals-references locals))))
    (is (equal '("os" "count" "f" "a" "b")
               (mapcar #'ts:reference-name
                       (subseq (ts:locals-references locals) 0 5))))
    (is (search "2 scopes, 6 definitions" (princ-to-string locals)))))

(python-test locals-resolution
  (multiple-value-bind (locals root) (analyze)
    (flet ((resolve (row column)
             (definition-position
              (ts:node-local-definition locals (identifier-at root row column)))))
      ;; Inside the function: the parameter, the local, and a module name.
      (is (equal '(2 6) (resolve 3 8)))    ; a      in  b = a + count
      (is (equal '(1 0) (resolve 3 12)))   ; count  seen from inside f
      (is (equal '(3 4) (resolve 4 11)))   ; b      in  return b + c + os
      (is (null (resolve 4 15)))           ; c      is defined nowhere
      (is (null (resolve 4 19)))           ; os     is not marked as a definition
      ;; At module level.
      (is (equal '(1 0) (resolve 5 6)))    ; count  in  x = f(count)
      (is (equal '(5 0) (resolve 6 6)))    ; x      in  print(x, a, later)
      (is (null (resolve 6 9)))            ; a      belongs to f
      (is (null (resolve 6 12)))           ; later  is used before it is defined
      (is (null (resolve 5 4)))            ; f      is not marked as a definition
      ;; A definition is local, and refers to itself.
      (is (equal '(3 4) (resolve 3 4)))    ; b      in  b = a + count
      (is (equal '(7 0) (resolve 7 0)))    ; later  in  later = 2
      ;; A name is not visible in the value that is being given to it.
      (is (equal '(8 0) (resolve 8 0)))    ; y      on the left of  y = y + 1
      (is (null (resolve 8 4))))           ; y      on the right
    (is (ts:node-local-p locals (identifier-at root 3 8)))
    (is (not (ts:node-local-p locals (identifier-at root 4 15))))
    ;; Nodes that the query did not mark, and nodes of another tree.
    (is (not (ts:node-local-p locals root)))
    (is (null (ts:node-local-reference locals root)))
    (is (not (ts:node-local-p locals (identifier-at (root *locals-source*) 3 8))))))

(python-test locals-references-and-scopes
  (multiple-value-bind (locals root) (analyze)
    (let* ((reference (ts:node-local-reference locals (identifier-at root 3 12)))
           (count (ts:reference-definition reference)))
      (is (string= "count" (ts:reference-name reference)))
      (is (ts:node-eq (identifier-at root 3 12) (ts:reference-node reference)))
      (is (string= "function_definition"
                   (ts:node-type (ts:scope-node (ts:reference-scope reference)))))
      (is (string= "count" (ts:definition-name count)))
      (is (string= "1" (ts:node-text (ts:definition-value-node count))))
      ;; Find usages: the definition itself and its two uses.
      (is (equal '((1 0) (3 12) (5 6))
                 (mapcar (lambda (reference)
                           (let ((point (ts:node-start-point
                                         (ts:reference-node reference))))
                             (list (ts:point-row point) (ts:point-column point))))
                         (ts:definition-references count))))
      (is (search "count (var) [1, 0], 3 references" (princ-to-string count))))
    (let ((unresolved (ts:node-local-reference locals (identifier-at root 4 15))))
      (is (null (ts:reference-definition unresolved)))
      (is (search "unresolved" (princ-to-string unresolved))))
    ;; The scope of any node, marked or not.
    (is (string= "function_definition"
                 (ts:node-type (ts:scope-node
                                (ts:node-local-scope locals (identifier-at root 4 11))))))
    (is (eq (ts:locals-root-scope locals)
            (ts:node-local-scope locals (identifier-at root 6 6))))
    (is (eq (ts:locals-root-scope locals) (ts:node-local-scope locals root)))))

(python-test locals-shadowing-and-nesting
  (multiple-value-bind (locals root)
      (analyze (format nil "~
v = 1
v = 2
def outer(v):
    def inner():
        return v
    g = lambda v: v
    return v
print(v)
"))
    (flet ((resolve (row column)
             (definition-position
              (ts:node-local-definition locals (identifier-at root row column)))))
      (is (= 4 (length (ts:locals-scopes locals))))
      (is (equal '(2 10) (resolve 4 15)))  ; v in inner: outer's parameter
      (is (equal '(5 15) (resolve 5 18)))  ; v in the lambda: its own parameter
      (is (equal '(2 10) (resolve 6 11)))  ; v in outer
      (is (equal '(1 0) (resolve 7 6))))   ; v at the end: the later assignment
    ;; inner's scope is inside outer's, which is inside the module's.
    (let ((inner (ts:node-local-scope locals (identifier-at root 4 15))))
      (is (string= "function_definition" (ts:node-type (ts:scope-node inner))))
      (is (eq (ts:locals-root-scope locals)
              (ts:scope-parent (ts:scope-parent inner)))))))

(python-test locals-scope-inherits
  ;; A scope may refuse to see the names around it.
  (let ((source (format nil "n = 1~%def f(a):~%    return a + n~%")))
    (multiple-value-bind (locals root) (analyze source)
      (is (ts:node-local-p locals (identifier-at root 2 15))))
    (multiple-value-bind (locals root)
        (analyze source
                 "((function_definition) @local.scope (#set! local.scope-inherits false))
                  (parameters (identifier) @local.definition)
                  (assignment left: (identifier) @local.definition)
                  (identifier) @local.reference")
      (is (not (ts:scope-inherits-p (second (ts:locals-scopes locals)))))
      (is (ts:node-local-p locals (identifier-at root 2 11)))         ; a
      (is (not (ts:node-local-p locals (identifier-at root 2 15))))   ; n
      (is (null (ts:definition-kind (first (ts:locals-definitions locals))))))))

(python-test locals-of-a-subtree
  ;; Analysing one function sees only what is inside it.
  (let* ((root (root *locals-source*))
         (function (find-node root "function_definition"))
         (locals (ts:analyze-locals (ts:make-query *python* *locals-query*) function)))
    (is (= 1 (length (ts:locals-scopes locals))))
    (is (ts:node-eq function (ts:scope-node (ts:locals-root-scope locals))))
    (is (equal '("a" "b") (mapcar #'ts:definition-name (ts:locals-definitions locals))))
    (is (ts:node-local-p locals (identifier-at root 3 8)))          ; a
    (is (not (ts:node-local-p locals (identifier-at root 3 12))))   ; count
    (is (null (ts:node-local-scope locals (identifier-at root 6 6))))))

(python-test is-local-predicates
  (multiple-value-bind (locals root) (analyze)
    (flet ((texts (pattern)
             (mapcar (lambda (capture) (ts:node-text (ts:capture-node capture)))
                     (ts:query-captures (ts:make-query *python* pattern) root))))
      (let ((everything (texts "(identifier) @id"))
            (local "((identifier) @id (#is? local))")
            (not-local "((identifier) @id (#is-not? local))"))
        (is (= 20 (length everything)))
        ;; Without *LOCALS* the assertions are ignored.
        (is (equal everything (texts local)))
        (is (equal everything (texts not-local)))
        (let ((ts:*locals* locals))
          (is (equal '("count" "a" "b" "a" "count" "b" "x" "count" "x" "later" "y")
                     (texts local)))
          (is (equal '("os" "f" "c" "os" "f" "print" "a" "later" "y")
                     (texts not-local)))
          (is (= 20 (+ (length (texts local)) (length (texts not-local)))))
          ;; Naming a capture tests that capture only.
          (is (equal '("f" "count" "print" "x")
                     (texts "((call function: (identifier) @fn
                                     arguments: (argument_list (identifier) @arg))
                              (#is? @arg local) (#is-not? @fn local))")))
          ;; Without a capture, every node of the match is tested.
          (is (null (texts "((call function: (identifier) @fn
                                   arguments: (argument_list (identifier) @arg))
                            (#is? local))")))
          ;; Other properties still mean nothing, and predicates can be off.
          (is (equal everything (texts "((identifier) @id (#is? frobnicated))")))
          (is (= 20 (length (ts:query-matches (ts:make-query *python* local) root
                                              :predicates nil)))))))))

(python-test define-property
  (let ((ts:*property-handlers* (let ((table (make-hash-table :test 'equal)))
                                  (maphash (lambda (k v) (setf (gethash k table) v))
                                           ts:*property-handlers*)
                                  table)))
    (ts:define-property "length" (node property)
      (= (length (ts:node-text node))
         (parse-integer (ts:property-value property))))
    (ts:define-property "undecided" (node property)
      :unknown)
    (flet ((texts (pattern)
             (mapcar (lambda (capture) (ts:node-text (ts:capture-node capture)))
                     (ts:query-captures (ts:make-query *python* pattern)
                                        (root "ab = cde + f")))))
      (is (equal '("ab") (texts "((identifier) @id (#is? length \"2\"))")))
      (is (equal '("cde" "f") (texts "((identifier) @id (#is-not? length \"2\"))")))
      (is (equal '("ab" "cde" "f") (texts "((identifier) @id (#is? undecided))")))
      (is (equal '("ab" "cde" "f") (texts "((identifier) @id (#is-not? undecided))"))))))

;;; ---------------------------------------------------------------------------
;;; Highlighting

(defvar *ruby*
  (handler-case (ts:load-language "ruby")
    (ts:language-not-found () nil)))

(defun span-list (spans &optional source)
  "SPANS as lists of start, end and name, or of text and name given SOURCE."
  (mapcar (lambda (span)
            (if source
                (list (subseq source (ts:span-start-byte span) (ts:span-end-byte span))
                      (ts:span-name span))
                (list (ts:span-start-byte span) (ts:span-end-byte span)
                      (ts:span-name span))))
          spans))

(defun highlight (highlights source &rest options)
  "Highlight the ASCII string SOURCE and describe the spans by their text."
  (span-list (apply #'ts:highlight-string
                    (if (typep highlights 'ts:highlighter)
                        highlights
                        (ts:make-highlighter *python* :highlights highlights))
                    source options)
             source))

(python-test highlight-spans
  (let* ((highlighter (ts:make-highlighter
                       *python* :highlights "(integer) @number (comment) @comment
                                             \"def\" @keyword"))
         (source (format nil "def f():~%    return 12  # twelve~%")))
    (is (eq *python* (ts:highlighter-language highlighter)))
    (is (typep (ts:highlighter-highlights highlighter) 'ts:query))
    (is (null (ts:highlighter-locals highlighter)))
    (is (null (ts:highlighter-injections highlighter)))
    (multiple-value-bind (spans tree) (ts:highlight-string highlighter source)
      (is (typep tree 'ts:tree))
      (is (every #'ts:highlight-span-p spans))
      (is (equal '((0 3 "keyword") (20 22 "number") (24 32 "comment"))
                 (span-list spans)))
      (is (every (lambda (span) (string= "python" (ts:span-language span))) spans))
      ;; A tree or a node will do.
      (is (equal (span-list spans)
                 (span-list (ts:highlight-tree highlighter tree))))
      (is (equal '((20 22 "number"))
                 (span-list (ts:highlight-tree
                             highlighter
                             (find-node (ts:tree-root-node tree) "return_statement"))))))
    (signals error (ts:make-highlighter *python*))
    (signals ts:query-syntax-error
      (ts:make-highlighter *python* :highlights "(nope) @x"))))

(python-test highlight-nesting-and-precedence
  ;; An inner node shows through the node around it.
  (is (equal '(("'a" "string") ("\\n" "escape") ("b'" "string"))
             (highlight "(string) @string (escape_sequence) @escape" "x = 'a\\nb'")))
  ;; The order of the patterns does not matter for nested nodes ...
  (is (equal '(("'a" "string") ("\\n" "escape") ("b'" "string"))
             (highlight "(escape_sequence) @escape (string) @string" "x = 'a\\nb'")))
  ;; ... but for one node the last pattern to match wins.
  (is (equal '(("f" "function") ("x" "variable"))
             (highlight "(identifier) @variable
                         (call function: (identifier) @function)"
                        "f(x)")))
  (is (equal '(("f" "variable") ("x" "variable"))
             (highlight "(call function: (identifier) @function)
                         (identifier) @variable"
                        "f(x)")))
  ;; Predicates narrow a pattern down.
  (is (equal '(("print" "function.builtin") ("f" "function"))
             (highlight "(call function: (identifier) @function)
                         ((call function: (identifier) @function.builtin)
                          (#eq? @function.builtin \"print\"))"
                        "print(f())")))
  ;; Neighbours with the same highlight are joined; private captures and the
  ;; captures of other kinds of query are not highlights.
  (is (equal '(("()" "punctuation")) (highlight "[\"(\" \")\"] @punctuation" "f()")))
  (is (null (highlight "(identifier) @_private (integer) @local.reference
                        (string) @injection.content"
                       "x = 1 + 'a'")))
  (is (null (highlight "(integer) @number" ""))))

(python-test highlight-range
  (let* ((highlighter (ts:make-highlighter *python* :highlights "(identifier) @id
                                                                (string) @string"))
         (source "aa = bb + 'a long string' + cc")
         (tree (ts:parse-string *python* source)))
    (is (equal '((0 2 "id") (5 7 "id") (10 25 "string") (28 30 "id"))
               (span-list (ts:highlight-tree highlighter tree))))
    ;; Spans are clipped to the range asked for.
    (is (equal '((6 7 "id") (10 14 "string"))
               (span-list (ts:highlight-tree highlighter tree
                                             :start-byte 6 :end-byte 14))))
    (is (equal '((28 30 "id"))
               (span-list (ts:highlight-tree highlighter tree :start-byte 26))))
    (is (null (ts:highlight-tree highlighter tree :start-byte 7 :end-byte 10)))))

(python-test highlight-locals
  (let* ((source (format nil "def f(a):~%    b = a~%    return a + b + c~%"))
         (highlights "(identifier) @variable
                      (parameters (identifier) @variable.parameter)
                      ((identifier) @variable.global (#is-not? local))")
         (plain (ts:make-highlighter *python* :highlights highlights))
         (aware (ts:make-highlighter *python* :highlights highlights
                                              :locals *locals-query*)))
    (is (typep (ts:highlighter-locals aware) 'ts:query))
    ;; Without a locals query nothing is known to be local.
    (is (equal '(("f" "variable.global") ("a" "variable.global")
                 ("b" "variable.global") ("a" "variable.global")
                 ("a" "variable.global") ("b" "variable.global")
                 ("c" "variable.global"))
               (highlight plain source)))
    ;; With one, uses of the parameter look like the parameter, the local
    ;; keeps its own highlight, and only the rest is global.
    (is (equal '(("f" "variable.global") ("a" "variable.parameter")
                 ("b" "variable") ("a" "variable.parameter")
                 ("a" "variable.parameter") ("b" "variable")
                 ("c" "variable.global"))
               (highlight aware source)))
    ;; A use is highlighted like its definition even when only the use is
    ;; in the part asked for.
    (is (equal '(("a" "variable.parameter") ("b" "variable") ("c" "variable.global"))
               (highlight aware source :start-byte 24)))
    ;; *LOCALS* is not left bound afterwards.
    (is (null ts:*locals*))))

(defparameter *ruby-in-python*
  "((call function: (identifier) @_name
          arguments: (argument_list (string (string_content) @injection.content)))
    (#eq? @_name \"ruby\")
    (#set! injection.language \"ruby\"))")

(defun ruby-highlighter ()
  (ts:make-highlighter *ruby* :highlights "(integer) @number (identifier) @function
                                           (string) @string"))

(defun ruby-finder (&optional (highlighter (ruby-highlighter)))
  (lambda (name) (and (string= name "ruby") highlighter)))

(python-test highlight-injection
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      (let* ((highlighter (ts:make-highlighter
                           *python* :highlights "(string) @string (integer) @number"
                                    :injections *ruby-in-python*))
             (source "ruby('puts 1 + 2'); other('puts 3'); x = 4"))
        (is (typep (ts:highlighter-injections highlighter) 'ts:query))
        ;; The Ruby code is highlighted as Ruby, on top of the Python string.
        (let ((spans (ts:highlight-string highlighter source
                                          :injections (ruby-finder))))
          (is (equal '(("'" "string") ("puts" "function") (" " "string")
                       ("1" "number") (" + " "string") ("2" "number") ("'" "string")
                       ("'puts 3'" "string") ("4" "number"))
                     (span-list spans source)))
          (is (equal '("python" "ruby" "python" "ruby" "python" "ruby" "python"
                       "python" "python")
                     (mapcar #'ts:span-language spans))))
        ;; Injections can be turned off, or the language may be unknown.
        (is (equal '(("'puts 1 + 2'" "string") ("'puts 3'" "string") ("4" "number"))
                   (highlight highlighter source :injections nil)))
        (is (equal '(("'puts 1 + 2'" "string") ("'puts 3'" "string") ("4" "number"))
                   (highlight highlighter source :injections (constantly nil))))
        ;; A range still works.
        (is (equal '((6 10 "function") (10 11 "string") (11 12 "number"))
                   (span-list (ts:highlight-string highlighter source
                                                   :injections (ruby-finder)
                                                   :start-byte 6 :end-byte 12)))))))

(python-test highlight-injection-language-capture
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      ;; The language is named by the text of a node: run(\"ruby\", \"code\").
      (let ((highlighter
              (ts:make-highlighter
               *python*
               :highlights "(string) @string"
               :injections "(call arguments: (argument_list
                              . (string (string_content) @injection.language)
                              (string (string_content) @injection.content)))")))
        (is (equal '(("'ruby'" "string") ("'" "string") ("1" "number") ("'" "string")
                     ("'nolang'" "string") ("'2'" "string"))
                   (highlight highlighter "run('ruby', '1'); run('nolang', '2')"
                              :injections (ruby-finder)))))))

(python-test highlight-injection-self-and-combined
  ;; Python inside a Python string, by injection.self; the nested string is
  ;; itself subject to injection, which the depth limit brings to an end.
  (let ((highlighter
          (ts:make-highlighter
           *python*
           :highlights "(integer) @number (string) @string"
           :injections "((call function: (identifier) @_f
                               arguments: (argument_list
                                           (string (string_content) @injection.content)))
                         (#eq? @_f \"py\") (#set! injection.self))")))
    (is (equal '(("'" "string") ("1" "number") (" + " "string") ("2" "number")
                 ("'" "string") ("3" "number"))
               (highlight highlighter "py('1 + 2'); 3")))
    (let ((ts:*injection-depth-limit* 0))
      (is (equal '(("'1 + 2'" "string") ("3" "number"))
                 (highlight highlighter "py('1 + 2'); 3")))))
  ;; injection.combined parses every match of a pattern as one document, so
  ;; a construct may be spread over several pieces.
  (flet ((highlighter (combined)
           (ts:make-highlighter
            *python*
            :highlights "(list (integer) @number)"
            :injections (format nil "((call function: (identifier) @_f
                                            arguments: (argument_list
                                                        (string (string_content)
                                                                @injection.content)))
                                      (#eq? @_f \"py\") (#set! injection.self)~:[~; (#set! injection.combined)~])"
                                combined))))
    (let ((source "py('[1,'); py('2]')"))
      (is (equal '(("1" "number") ("2" "number"))
                 (highlight (highlighter t) source)))
      ;; Apart, neither piece is a list.
      (is (null (highlight (highlighter nil) source))))))

(python-test highlight-rendering
  (let* ((highlighter (ts:make-highlighter
                       *python* :highlights "(integer) @number (comment) @comment
                                             (identifier) @variable
                                             (call function: (identifier) @function.method)
                                             (string) @string"))
         (source (format nil "f(1, x)  # <&>~%s = \"é\"~%"))
         (tree (ts:parse-string *python* source))
         (escape (code-char 27)))
    ;; Every piece of the text is passed on, in order.
    (let ((pieces '()))
      (ts:map-highlighted-text (lambda (text span)
                                 (push (cons text (and span (ts:span-name span)))
                                       pieces))
                               highlighter tree)
      (is (string= source (apply #'concatenate 'string
                                 (mapcar #'car (reverse pieces)))))
      (is (equal '(("f" . "function.method") ("(" . nil) ("1" . "number") (", " . nil))
                 (subseq (reverse pieces) 0 4))))
    ;; For a terminal.  function.method falls back on the style of function;
    ;; variable has no style and is left plain.
    (is (string= (format nil "~C[34mf~C[0m(~C[33m1~C[0m, x)  ~C[90m# <&>~C[0m~%s = ~C[32m\"é\"~C[0m~%"
                         escape escape escape escape escape escape escape escape)
                 (with-output-to-string (stream)
                   (ts:write-highlighted-ansi highlighter tree :stream stream))))
    (is (string= (format nil "f(~C[1m1~C[0m, x)  # <&>~%s = \"é\"~%" escape escape)
                 (with-output-to-string (stream)
                   (ts:write-highlighted-ansi highlighter tree :stream stream
                                              :theme '(("number" . "1"))))))
    ;; As HTML.
    (is (string= (format nil "<span class=\"ts-function-method\">f</span>(~
                              <span class=\"ts-number\">1</span>, ~
                              <span class=\"ts-variable\">x</span>)  ~
                              <span class=\"ts-comment\"># &lt;&amp;&gt;</span>~%~
                              <span class=\"ts-variable\">s</span> = ~
                              <span class=\"ts-string\">&quot;é&quot;</span>~%")
                 (with-output-to-string (stream)
                   (ts:write-highlighted-html highlighter tree :stream stream))))
    (is (string= "<span class=\"hl-number\">1</span>"
                 (with-output-to-string (stream)
                   (ts:write-highlighted-html highlighter tree :stream stream
                                              :class-prefix "hl-"
                                              :start-byte 2 :end-byte 3))))
    ;; Text in another encoding is decoded for output.
    (let ((wide (ts:parse-string *python* source :encoding :utf-16le)))
      (is (string= (with-output-to-string (stream)
                     (ts:write-highlighted-html highlighter tree :stream stream))
                   (with-output-to-string (stream)
                     (ts:write-highlighted-html highlighter wide :stream stream)))))
    ;; The text is needed.
    (let ((bare (ts:parse-input *python* (chunk-reader source 100))))
      (signals ts:missing-source
        (ts:write-highlighted-ansi highlighter bare :stream (make-broadcast-stream))))))

(python-test highlighter-files
  (uiop:with-temporary-file (:pathname marker)
    (let* ((root (uiop:ensure-directory-pathname
                  (format nil "~A-queries" (uiop:native-namestring marker))))
           (directory (merge-pathnames "python/" root)))
      (ensure-directories-exist directory)
      (unwind-protect
           (flet ((write-query (name text)
                    (with-open-file (stream (merge-pathnames name directory)
                                            :direction :output :if-exists :supersede)
                      (write-string text stream))))
             ;; No highlights.scm yet.
             (signals ts:highlighter-not-found
               (ts:load-highlighter *python* :directory directory))
             (write-query "highlights.scm" "(integer) @number")
             (let ((highlighter (ts:load-highlighter "python" :directory directory)))
               (is (null (ts:highlighter-locals highlighter)))
               (is (equal '(("1" "number")) (highlight highlighter "x = 1"))))
             (write-query "locals.scm" *locals-query*)
             (write-query "injections.scm" *ruby-in-python*)
             (let ((highlighter (ts:load-highlighter *python* :directory directory)))
               (is (typep (ts:highlighter-locals highlighter) 'ts:query))
               (is (typep (ts:highlighter-injections highlighter) 'ts:query)))
             ;; Found by language name through the query directories.
             (let ((ts:*query-directories* (list root)))
               (is (equal '(("1" "number"))
                          (highlight (ts:load-highlighter "python") "x = 1")))))
        (uiop:delete-directory-tree root :validate t))))
  (signals ts:highlighter-not-found
    (ts:load-highlighter *python* :directory "/nonexistent-queries/"))
  ;; The registry.
  (let ((ts::*highlighters* (make-hash-table :test 'equal))
        (highlighter (ts:make-highlighter *python* :highlights "(integer) @number")))
    (is (eq highlighter (ts:register-highlighter highlighter)))
    (is (eq highlighter (ts:find-highlighter "python")))
    (is (eq highlighter (ts:find-highlighter :python)))
    (ts:register-highlighter highlighter "py")
    (is (eq highlighter (ts:find-highlighter "py")))
    (is (null (ts:find-highlighter "surely-no-such-language")))))

;;; Updating highlights after an edit

(defun python-query-directory ()
  "A directory with a highlights.scm for Python: the installed one if there
is one, and otherwise one made for the purpose."
  (or (loop for root in (ts::query-directories)
            for directory = (merge-pathnames "python/" root)
            when (probe-file (merge-pathnames "highlights.scm" directory))
              return directory)
      (let ((directory (merge-pathnames "cl-tree-sitter-test-queries/python/"
                                        (uiop:temporary-directory))))
        (ensure-directories-exist directory)
        (with-open-file (stream (merge-pathnames "highlights.scm" directory)
                                :direction :output :if-exists :supersede)
          (write-string "(identifier) @variable (string) @string (comment) @comment
                         (integer) @number \"def\" @keyword
                         (call function: (identifier) @function)" stream))
        directory)))

(defun edit-source (source position delete insert)
  "SOURCE (ASCII) with DELETE characters at POSITION replaced by INSERT, and
the INPUT-EDIT that describes the change."
  (let ((new (concatenate 'string (subseq source 0 position) insert
                          (subseq source (+ position delete)))))
    (values new
            (ts:make-input-edit
             :start-byte position
             :old-end-byte (+ position delete)
             :new-end-byte (+ position (length insert))
             :start-point (ts:byte-offset-point source position)
             :old-end-point (ts:byte-offset-point source (+ position delete))
             :new-end-point (ts:byte-offset-point new (+ position (length insert)))))))

(defun check-updates (highlighter source edits &rest options)
  "Apply EDITS, each a list of position, deletion count and insertion, to
SOURCE one after another, updating the highlights each time and comparing
them with highlighting from scratch.  Returns the stretches highlighted
afresh as a list of (start end document-length)."
  (let* ((tree (ts:parse-string (ts:highlighter-language highlighter) source))
         (spans (apply #'ts:highlight-tree highlighter tree options))
         (stretches '()))
    (loop for (position delete insert) in edits
          do (multiple-value-bind (new-source edit)
                 (edit-source source position delete insert)
               (ts:tree-edit tree edit)
               (let ((new-tree (ts:parse-string (ts:highlighter-language highlighter)
                                                new-source :old-tree tree)))
                 (multiple-value-bind (new-spans start end)
                     (apply #'ts:update-highlights highlighter spans tree new-tree
                            edit options)
                   (is (equal (span-list (apply #'ts:highlight-tree highlighter
                                                new-tree options))
                              (span-list new-spans))
                       "After replacing ~D at ~D with ~S in ~S" delete position
                       insert source)
                   (is (equal (mapcar #'ts:span-language
                                      (apply #'ts:highlight-tree highlighter
                                             new-tree options))
                              (mapcar #'ts:span-language new-spans)))
                   (push (list start end (length new-source)) stretches)
                   (setf source new-source tree new-tree spans new-spans)))))
    (nreverse stretches)))

(defparameter *update-source*
  (format nil "import os~%~
               def first(a, b):~%    return a + b  # sum~%~
               def second(c):~%    s = 'text'~%    return len(s) + c~%~
               x = first(1, 2)~%y = second(x)~%print(x, y)~%"))

(defparameter *update-edits*
  '((0 0 "# top")                       ; a comment in front of everything
    (5 0 #.(string #\Newline))          ; which becomes a line of its own
    (20 5 "one")                        ; rename: first -> one
    (40 0 "1 + ")                       ; grow an expression
    (40 4 "")                           ; and take it back
    (75 1 "\"")                         ; unbalance a string
    (80 1 "\"")                         ; and balance it again
    (60 0 "'")                          ; open a string that swallows a line
    (60 1 "")
    (95 0 "(")                          ; a syntax error
    (95 1 "")
    (30 60 "")                          ; delete most of both functions
    (0 6 "")                            ; delete the comment
    (10 0 "def third():
    pass
")))

(python-test update-highlights
  (let* ((highlighter (ts:load-highlighter *python*
                                           :directory (python-query-directory)))
         (stretches (check-updates highlighter *update-source* *update-edits*)))
    ;; Small edits leave most of the document alone.
    (destructuring-bind (start end length) (first stretches)
      (is (= 0 start))
      (is (< end (floor length 4))))
    (destructuring-bind (start end length) (third stretches)
      (is (< 0 start))
      (is (< (- end start) (floor length 4)))))
  ;; Nested highlights and predicates.
  (check-updates (ts:make-highlighter
                  *python*
                  :highlights "(string) @string (escape_sequence) @escape
                               (identifier) @variable
                               ((identifier) @constant (#match? @constant \"^[A-Z]+$\"))
                               (call function: (identifier) @function)")
                 "name = f('a\\nb', OTHER)"
                 '((0 4 "NAME") (0 4 "Name") (11 2 "") (9 0 "\\t") (22 0 "S")
                   (7 1 "g") (7 0 "x = ") (0 0 "  "))))

(python-test update-highlights-edge-cases
  (let ((highlighter (ts:make-highlighter *python* :highlights "(integer) @number
                                                               (identifier) @id")))
    ;; From and to nothing, and edits at the very ends.
    (check-updates highlighter "" '((0 0 "x = 1") (5 0 "2") (0 1 "yy") (0 7 "")))
    ;; Several edits at once.
    (let* ((source "a = 1; b = 2; c = 3")
           (tree (ts:parse-string *python* source))
           (spans (ts:highlight-tree highlighter tree))
           (edits '()))
      (dolist (change '((14 0 "long") (0 1 "aaa") (9 1 "bbb")))
        (multiple-value-bind (new edit) (apply #'edit-source source change)
          (ts:tree-edit tree edit)
          (push edit edits)
          (setf source new)))
      (is (string= "aaa = 1; bbb = 2; longc = 3" source))
      (let ((new-tree (ts:parse-string *python* source :old-tree tree)))
        (multiple-value-bind (new-spans start end)
            (ts:update-highlights highlighter spans tree new-tree (reverse edits))
          (is (equal (span-list (ts:highlight-tree highlighter new-tree))
                     (span-list new-spans)))
          (is (= 0 start))
          (is (<= 22 end (length source)))
          ;; Spans before the change are the same objects.
          (is (not (eq (first spans) (first new-spans)))))))
    ;; An unchanged prefix is shared with the old list.
    (let* ((source "a = 1; b = 2; c = 3")
           (tree (ts:parse-string *python* source))
           (spans (ts:highlight-tree highlighter tree)))
      (multiple-value-bind (new edit) (edit-source source 18 1 "42")
        (ts:tree-edit tree edit)
        (let ((new-spans (ts:update-highlights
                          highlighter spans tree
                          (ts:parse-string *python* new :old-tree tree) edit)))
          (is (eq (first spans) (first new-spans)))
          (is (eq (fourth spans) (fourth new-spans)))
          (is (equal '(18 20 "number") (first (last (span-list new-spans))))))))))

(python-test update-highlights-locals
  (let ((highlighter (ts:make-highlighter
                      *python*
                      :highlights "(identifier) @variable
                                   (parameters (identifier) @variable.parameter)
                                   ((identifier) @variable.global (#is-not? local))"
                      :locals *locals-query*)))
    ;; Renaming a parameter changes the highlight of every use after it.
    (let ((stretches
            (check-updates highlighter
                           (format nil "n = 1~%def f(a):~%    b = a~%    return a + b + n~%print(a, n)~%")
                           '((12 1 "z") (12 1 "a") (0 1 "m") (0 1 "n")
                             (20 5 "") (6 0 "q = 2
")))))
      ;; Renaming the parameter reaches its uses in the function, and no
      ;; further.
      (destructuring-bind (start end length) (first stretches)
        (is (<= start 12))
        (is (<= 38 end))
        (is (< end length))))))

(python-test update-highlights-injections
  (let ((self (ts:make-highlighter
               *python*
               :highlights "(integer) @number (string) @string"
               :injections "((call function: (identifier) @_f
                                   arguments: (argument_list
                                               (string (string_content) @injection.content)))
                             (#eq? @_f \"py\") (#set! injection.self))")))
    ;; An edit inside injected text may change all of it.
    (let ((stretches (check-updates self "a = 1; py('1 + 2 + 3'); b = 4"
                                    '((16 0 " + [4") (22 0 "]") (11 0 "\"") (11 1 "")
                                      (7 2 "no") (7 2 "py") (0 0 "c = 5; ")))))
      (destructuring-bind (start end length) (first stretches)
        (declare (ignore length))
        (is (<= start 11))
        (is (>= end 25))))
    ;; The same with injections left out.
    (check-updates self "a = 1; py('1 + 2 + 3'); b = 4"
                   '((16 0 " + [4") (7 2 "no") (7 2 "py"))
                   :injections nil))
  ;; The pieces of a combined injection are highlighted together.
  (let ((combined (ts:make-highlighter
                   *python*
                   :highlights "(list (integer) @number)"
                   :injections "((call function: (identifier) @_f
                                       arguments: (argument_list
                                                   (string (string_content)
                                                           @injection.content)))
                                 (#eq? @_f \"py\") (#set! injection.self)
                                 (#set! injection.combined))")))
    (check-updates combined "py('[1,'); x = 0; py('2]')"
                   '((22 1 "") (22 0 "]") (5 1 "") (5 0 "9") (11 0 "y = 1; "))))
  ;; A combined injection is whole even when only part of it is asked for.
  (let ((combined (ts:make-highlighter
                   *python*
                   :highlights "(list (integer) @number)"
                   :injections "((call function: (identifier) @_f
                                       arguments: (argument_list
                                                   (string (string_content)
                                                           @injection.content)))
                                 (#eq? @_f \"py\") (#set! injection.self)
                                 (#set! injection.combined))")))
    (is (equal '(("2" "number"))
               (highlight combined "py('[1,'); x = 0; py('2]')" :start-byte 12)))))

;;; ---------------------------------------------------------------------------
;;; Characters and bytes

(test character-offsets
  (let ((text (format nil "a→𝄞b~%é = 1")))
    ;; UTF-8: a is 1 byte, → is 3, 𝄞 is 4, é is 2.
    (is (equal '(0 1 4 8 9 10 12 13)
               (loop for index from 0 to 7
                     collect (ts:character-byte-offset text index))))
    (is (= 16 (ts:character-byte-offset text (length text))))
    ;; UTF-16: two bytes each, four for 𝄞.
    (is (equal '(0 2 4 8 10 12 14)
               (loop for index from 0 to 6
                     collect (ts:character-byte-offset text index
                                                       :encoding :utf-16le))))
    ;; And back, from a string or from octets.
    (dolist (encoding '(:utf-8 :utf-16le :utf-16be))
      (let ((octets (babel:string-to-octets text :encoding encoding)))
        (dotimes (index (1+ (length text)))
          (let ((offset (ts:character-byte-offset text index :encoding encoding)))
            (is (= index (ts:byte-character-offset text offset :encoding encoding)))
            (is (= index (ts:byte-character-offset octets offset :encoding encoding)))
            ;; The point agrees with the one worked out from bytes.
            (is (equalp (ts:byte-offset-point octets offset :encoding encoding)
                        (ts:character-point text index :encoding encoding)))))))
    (is (point= (ts:character-point text 3) 0 8))
    (is (point= (ts:character-point text 6) 1 2))
    (is (point= (ts:character-point text 5) 1 0))
    (is (= 0 (ts:character-byte-offset "" 0)))
    (is (= 0 (ts:byte-character-offset "" 0)))))

(python-test node-character-range
  (let ((text (format nil "s = 'é→'~%name = s")))
    (dolist (encoding '(:utf-8 :utf-16le))
      (let* ((tree (ts:parse-string *python* text :encoding encoding))
             (root (ts:tree-root-node tree)))
        (ts:do-tree (node root)
          (multiple-value-bind (start end) (ts:node-character-range node)
            (is (string= (ts:node-text node) (subseq text start end)))))
        (is (equal '(4 8) (multiple-value-list
                           (ts:node-character-range (find-node root "string")))))))
    (signals ts:missing-source
      (ts:node-character-range
       (ts:tree-root-node (ts:parse-input *python* (chunk-reader text 100)))))))

(python-test string-edit
  ;; An edit given in characters, in text where they differ from bytes.
  (let* ((old (format nil "s = 'é→'~%x = 1"))
         (new (format nil "s = 'é→𝄞!'~%x = 1"))
         (edit (ts:make-string-edit old new 7 7 9)))
    (is (= 10 (ts:input-edit-start-byte edit)))
    (is (= 10 (ts:input-edit-old-end-byte edit)))
    (is (= 15 (ts:input-edit-new-end-byte edit)))
    (is (point= (ts:input-edit-start-point edit) 0 10))
    (is (point= (ts:input-edit-new-end-point edit) 0 15))
    (dolist (encoding '(:utf-8 :utf-16le))
      (let ((tree (ts:parse-string *python* old :encoding encoding)))
        (ts:tree-edit tree (ts:make-string-edit old new 7 7 9 :encoding encoding))
        (is (string= (ts:node-string (ts:tree-root-node
                                      (ts:parse-string *python* new :encoding encoding)))
                     (ts:node-string (ts:tree-root-node
                                      (ts:parse-string *python* new :old-tree tree
                                                                    :encoding encoding)))))))
    ;; A replacement that spans lines.
    (let* ((old (format nil "a = 1~%b = 2~%c = 3"))
           (new "a = 1; c = 3")
           (edit (ts:make-string-edit old new 5 12 7)))
      (is (point= (ts:input-edit-old-end-point edit) 2 0))
      (is (point= (ts:input-edit-new-end-point edit) 0 7)))))

;;; ---------------------------------------------------------------------------
;;; Tags

(defparameter *tags-query*
  "(class_definition name: (identifier) @name) @definition.class
(function_definition name: (identifier) @name) @definition.function
(call function: [(identifier) @name
                 (attribute attribute: (identifier) @name)]) @reference.call")

(defparameter *tags-source*
  (format nil "~
# Says hello.
# Politely.
def greet(name):
    print('Hello', name)

class Greeter:
    def run(self):
        greet(self.name.upper())
"))

(defun tag-list (tags)
  (mapcar (lambda (tag)
            (list (ts:tag-name tag) (ts:tag-kind tag)
                  (if (ts:tag-definition-p tag) :def :ref)))
          tags))

(python-test tags
  (let* ((tree (ts:parse-string *python* *tags-source*))
         (query (ts:make-query *python* *tags-query*))
         (tags (ts:tree-tags query tree)))
    (is (every #'ts:tag-p tags))
    (is (equal '(("greet" "function" :def) ("print" "call" :ref)
                 ("Greeter" "class" :def) ("run" "function" :def)
                 ("greet" "call" :ref) ("upper" "call" :ref))
               (tag-list tags)))
    (let ((greet (first tags)) (call (fifth tags)))
      (is (string= "def greet(name):" (ts:tag-line greet)))
      (is (string= "function_definition" (ts:node-type (ts:tag-node greet))))
      (is (string= "identifier" (ts:node-type (ts:tag-name-node greet))))
      (is (point= (ts:node-start-point (ts:tag-name-node greet)) 2 4))
      (is (null (ts:tag-docs greet)))
      ;; The line is trimmed.
      (is (string= "greet(self.name.upper())" (ts:tag-line call)))
      (is (string= "call" (ts:node-type (ts:tag-node call))))
      (is (search "call use of greet [7, 8]" (princ-to-string call)))
      (is (search "function definition of greet" (princ-to-string greet))))
    ;; A node, or part of the document.
    (is (equal '(("Greeter" "class" :def) ("run" "function" :def)
                 ("greet" "call" :ref) ("upper" "call" :ref))
               (tag-list (ts:tree-tags query (find-node (ts:tree-root-node tree)
                                                        "class_definition")))))
    (is (equal '(("greet" "function" :def) ("print" "call" :ref))
               (tag-list (ts:tree-tags query tree :end-byte 60))))
    ;; Patterns without a @name make no tags.
    (is (null (ts:tree-tags (ts:make-query *python* "(call) @reference.call") tree)))
    (is (null (ts:tree-tags query (ts:parse-string *python* ""))))
    ;; In another encoding.
    (let ((wide (ts:tree-tags query (ts:parse-string *python* *tags-source*
                                                     :encoding :utf-16le))))
      (is (equal (tag-list tags) (tag-list wide)))
      (is (equal (mapcar #'ts:tag-line tags) (mapcar #'ts:tag-line wide))))
    (signals ts:missing-source
      (ts:tree-tags query (ts:parse-input *python* (chunk-reader *tags-source* 100))))))

(python-test tags-docs
  (let ((tree (ts:parse-string *python* *tags-source*)))
    (flet ((docs (query)
             (ts:tag-docs (first (ts:tree-tags (ts:make-query *python* query) tree)))))
      ;; The comments before a function, as they are ...
      (is (string= (format nil "# Says hello.~%# Politely.")
                   (docs "((comment)+ @doc . (function_definition name: (identifier) @name)
                           @definition.function)")))
      ;; ... and with the comment signs taken off.
      (is (string= (format nil "Says hello.~%Politely.")
                   (docs "((comment)+ @doc . (function_definition name: (identifier) @name)
                           @definition.function
                          (#strip! @doc \"^#\\\\s*\"))")))))
  ;; Only the comments right next to the definition count.
  (let ((tree (ts:parse-string *python* (format nil "# far away~%~%# near~%# nearer~%def f():~%    pass~%"))))
    (flet ((docs (query)
             (ts:tag-docs (first (ts:tree-tags (ts:make-query *python* query) tree)))))
      (is (string= (format nil "# far away~%# near~%# nearer")
                   (docs "((comment)+ @doc (function_definition name: (identifier) @name)
                           @definition.function)")))
      (is (string= (format nil "# near~%# nearer")
                   (docs "((comment)+ @doc (function_definition name: (identifier) @name)
                           @definition.function
                          (#select-adjacent! @doc @definition.function))"))))))

(python-test tags-skip-locals
  (let ((tree (ts:parse-string *python* (format nil "def run(callback):~%    callback()~%    other()~%callback()~%")))
        (asserting "(function_definition name: (identifier) @name) @definition.function
                    ((call function: (identifier) @name) @reference.call
                     (#is-not? local))")
        (locals "(function_definition) @local.scope
                 (parameters (identifier) @local.definition)"))
    (flet ((tags (query &rest options)
             (tag-list (apply #'ts:tree-tags (ts:make-query *python* query) tree
                              options))))
      ;; Without knowing what is local, every call is a tag.
      (is (equal '(("run" "function" :def) ("callback" "call" :ref)
                   ("other" "call" :ref) ("callback" "call" :ref))
                 (tags asserting)))
      ;; A pattern that says so leaves local names out, going by a locals
      ;; query or by scopes and definitions marked in the tags query itself.
      (is (equal '(("run" "function" :def) ("other" "call" :ref)
                   ("callback" "call" :ref))
                 (tags asserting :locals (ts:make-query *python* locals))))
      (is (equal '(("run" "function" :def) ("other" "call" :ref)
                   ("callback" "call" :ref))
                 (tags (concatenate 'string asserting locals))))
      ;; A pattern that does not say so is not affected.
      (is (equal '(("run" "function" :def) ("callback" "call" :ref)
                   ("other" "call" :ref) ("callback" "call" :ref))
                 (tags (concatenate 'string *tags-query* locals))))
      ;; Hoisting counts here too.
      (is (equal '(("run" "function" :def) ("other" "call" :ref))
                 (tags asserting
                       :locals (ts:make-query *python* "(assignment left: (identifier) @local.definition)
                                                        (parameters (identifier) @local.definition)")
                       :hoist t)
                 ) "run's parameter is local to the module when there are no scopes"))))

(python-test tags-one-per-name
  ;; A name matched as a definition and as a use is a definition, whichever
  ;; pattern comes first; otherwise the first pattern wins.
  (let ((tree (ts:parse-string *python* (format nil "def f():~%    pass~%f()~%"))))
    (flet ((tags (query)
             (mapcar (lambda (tag)
                       (list (ts:tag-name tag) (ts:tag-kind tag)
                             (ts:tag-definition-p tag)))
                     (ts:tree-tags (ts:make-query *python* query) tree))))
      (is (equal '(("f" "function" t) ("f" "name" nil))
                 (tags "((identifier) @name) @reference.name
                        (function_definition name: (identifier) @name) @definition.function")))
      (is (equal '(("f" "function" t) ("f" "name" nil))
                 (tags "(function_definition name: (identifier) @name) @definition.function
                        ((identifier) @name) @reference.name")))
      (is (equal '(("f" "name" nil) ("f" "name" nil))
                 (tags "((identifier) @name) @reference.name
                        (call function: (identifier) @name) @reference.call"))))))

(python-test tags-query-files
  (signals ts:query-file-not-found
    (ts:load-query *python* "tags" :directory "/nonexistent-queries/"))
  (uiop:with-temporary-file (:pathname marker)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A-tags/python" (uiop:native-namestring marker)))))
      (ensure-directories-exist directory)
      (unwind-protect
           (progn
             (with-open-file (stream (merge-pathnames "tags.scm" directory)
                                     :direction :output)
               (write-string *tags-query* stream))
             (is (= 6 (length (ts:tree-tags (ts:load-query "python" "tags"
                                                           :directory directory)
                                            (ts:parse-string *python* *tags-source*)))))
             (let ((ts:*query-directories*
                     (list (uiop:pathname-parent-directory-pathname directory))))
               (is (typep (ts:load-query *python* "tags") 'ts:query))
               (signals ts:query-file-not-found (ts:load-query *python* "folds"))))
        (uiop:delete-directory-tree
         (uiop:pathname-parent-directory-pathname directory) :validate t)))))

;;; ---------------------------------------------------------------------------
;;; Hoisted definitions

(defparameter *hoist-query*
  "(function_definition) @local.scope
((function_definition name: (identifier) @local.definition.function)
 (#set! local.definition-scope \"parent\"))
(parameters (identifier) @local.definition.parameter)
(assignment left: (identifier) @local.definition.var)
(identifier) @local.reference")

(defparameter *hoist-source*
  (format nil "~
helper()
v
def helper():
    return later() + v
def later():
    pass
v = 1
helper()
"))

(python-test locals-hoisting
  (let ((root (root *hoist-source*))
        (query (ts:make-query *python* *hoist-query*)))
    (flet ((resolve (locals row column)
             (definition-position
              (ts:node-local-definition locals (identifier-at root row column)))))
      ;; Without hoisting, a name is unknown until it has been defined.
      (let ((locals (ts:analyze-locals query root)))
        (is (notany #'ts:definition-hoisted-p (ts:locals-definitions locals)))
        (is (null (resolve locals 0 0)))             ; helper, before its def
        (is (null (resolve locals 3 11)))            ; later, before its def
        (is (null (resolve locals 3 21)))            ; v, before its assignment
        (is (equal '(2 4) (resolve locals 7 0))))    ; helper, afterwards
      ;; Hoisting the functions makes them visible throughout their scope.
      (let ((locals (ts:analyze-locals query root :hoist '("function"))))
        (is (equal '("helper" "later")
                   (mapcar #'ts:definition-name
                           (remove-if-not #'ts:definition-hoisted-p
                                          (ts:locals-definitions locals)))))
        (is (equal '(2 4) (resolve locals 0 0)))
        (is (equal '(4 4) (resolve locals 3 11)))
        (is (null (resolve locals 1 0)))             ; v is a var, not hoisted
        (is (null (resolve locals 3 21)))
        (is (equal '(2 4) (resolve locals 7 0)))
        ;; The uses are recorded with the definition.
        (is (= 3 (length (ts:definition-references
                          (ts:node-local-definition locals (identifier-at root 2 4)))))))
      ;; Hoisting everything.
      (let ((locals (ts:analyze-locals query root :hoist t)))
        (is (every #'ts:definition-hoisted-p (ts:locals-definitions locals)))
        (is (equal '(6 0) (resolve locals 1 0)))
        (is (equal '(6 0) (resolve locals 3 21))))))
  ;; A pattern can say so itself.
  (let* ((root (root *hoist-source*))
         (locals (ts:analyze-locals
                  (ts:make-query *python* "
                    (function_definition) @local.scope
                    ((function_definition name: (identifier) @local.definition.function)
                     (#set! local.definition-scope \"parent\")
                     (#set! local.definition-hoisted))
                    (assignment left: (identifier) @local.definition.var)
                    (identifier) @local.reference")
                  root)))
    (is (ts:node-local-p locals (identifier-at root 0 0)))
    (is (not (ts:node-local-p locals (identifier-at root 1 0)))))
  ;; An earlier definition in the same scope still wins over a hoisted one,
  ;; and an inner scope is searched before an outer one.
  (let* ((source (format nil "def f():~%    pass~%f~%def f():~%    pass~%f~%def g():~%    f~%    def f():~%        pass~%"))
         (root (root source))
         (locals (ts:analyze-locals (ts:make-query *python* *hoist-query*) root
                                    :hoist '("function"))))
    (flet ((resolve (row column)
             (definition-position
              (ts:node-local-definition locals (identifier-at root row column)))))
      (is (equal '(0 4) (resolve 2 0)))
      (is (equal '(3 4) (resolve 5 0)))
      (is (equal '(8 8) (resolve 7 4))))))

(python-test highlight-hoisting
  (let* ((source (format nil "helper()~%def helper():~%    pass~%other()~%"))
         (highlights "(identifier) @variable
                      (function_definition name: (identifier) @function)
                      ((identifier) @variable.global (#is-not? local))")
         (plain (ts:make-highlighter *python* :highlights highlights
                                              :locals *hoist-query*))
         (hoisting (ts:make-highlighter *python* :highlights highlights
                                                 :locals *hoist-query*
                                                 :hoist '("function"))))
    (is (equal '(("helper" "variable.global") ("helper" "function")
                 ("other" "variable.global"))
               (highlight plain source)))
    (is (equal '(("helper" "function") ("helper" "function")
                 ("other" "variable.global"))
               (highlight hoisting source)))))

(python-test locals-definition-scope
  (let ((source (format nil "def f(a):~%    def g():~%        pass~%    g~%g~%f~%")))
    (flet ((names (query)
             (multiple-value-bind (locals root) (analyze source query)
               (list (mapcar #'ts:definition-name
                             (ts:scope-definitions (ts:locals-root-scope locals)))
                     (ts:node-local-p locals (identifier-at root 3 4))
                     (ts:node-local-p locals (identifier-at root 4 0))
                     (ts:node-local-p locals (identifier-at root 5 0))))))
      ;; By default a function's name falls into the function's own scope.
      (is (equal '(() nil nil nil)
                 (names "(function_definition) @local.scope
                         (function_definition name: (identifier) @local.definition)
                         (identifier) @local.reference")))
      ;; It can be given to the scope outside ...
      (is (equal '(("f") t nil t)
                 (names "(function_definition) @local.scope
                         ((function_definition name: (identifier) @local.definition)
                          (#set! local.definition-scope \"parent\"))
                         (identifier) @local.reference")))
      ;; ... or to the outermost one.
      (is (equal '(("f" "g") t t t)
                 (names "(function_definition) @local.scope
                         ((function_definition name: (identifier) @local.definition)
                          (#set! local.definition-scope \"global\"))
                         (identifier) @local.reference"))))))

;;; ---------------------------------------------------------------------------
;;; Folds

(defparameter *folds-source*
  (format nil "~
import os
class A:
    def f(self):
        if self:
            return [
                1,
            ]
    def g(self): pass

x = 1
"))

(defun fold-list (folds)
  (mapcar (lambda (fold)
            (list (ts:node-type (ts:fold-node fold))
                  (ts:fold-start-row fold) (ts:fold-end-row fold)))
          folds))

(python-test folds
  (let ((tree (ts:parse-string *python* *folds-source*))
        (query (ts:make-query *python* "[(class_definition) (function_definition)
                                         (if_statement) (list)] @fold")))
    (let ((folds (ts:tree-folds query tree)))
      (is (every #'ts:fold-p folds))
      ;; Outer folds first; g is on one line and makes none.
      (is (equal '(("class_definition" 1 7) ("function_definition" 2 6)
                   ("if_statement" 3 6) ("list" 4 6))
                 (fold-list folds)))
      (is (search "class_definition, rows 1 to 7" (princ-to-string (first folds)))))
    ;; Nodes that cover the same lines make one fold, for the outermost.
    (is (equal '(("if_statement" 3 6) ("block" 4 6))
               (fold-list (ts:tree-folds
                           (ts:make-query *python* "(if_statement) @fold (block) @fold.inner
                                                    (list) @fold")
                           (find-node (ts:tree-root-node tree) "function_definition")))))
    (is (equal '(("if_statement" 3 6) ("block" 4 6))
               (fold-list (ts:tree-folds
                           (ts:make-query *python* "(list) @fold (block) @fold
                                                    (if_statement) @fold")
                           (find-node (ts:tree-root-node tree) "function_definition")))))
    ;; Part of the document; other captures are not folds.
    (is (equal '(("list" 4 6))
               (fold-list (ts:tree-folds (ts:make-query *python* "(list) @fold
                                                                  (class_definition) @other")
                                         tree :start-byte 60))))
    (is (null (ts:tree-folds query (ts:parse-string *python* "x = 1"))))
    ;; A node that ends at the start of a line does not take that line in.
    (is (equal '(("module" 0 1))
               (fold-list (ts:tree-folds (ts:make-query *python* "(module) @fold")
                                         (ts:parse-string *python*
                                                          (format nil "a = 1~%b = 2~%"))))))))

;;; ---------------------------------------------------------------------------
;;; Indentation

(defparameter *indents-query*
  "[(function_definition) (class_definition) (if_statement) (for_statement)
 (while_statement) (list) (dictionary) (argument_list)] @indent.begin
[(else_clause) (elif_clause) \")\" \"]\" \"}\"] @indent.branch
[\")\" \"]\" \"}\"] @indent.end
(string) @indent.auto
(comment) @indent.ignore
(return_statement) @indent.dedent")

(defun indents (source &optional (query *indents-query*) &rest options)
  (apply #'ts:tree-indents (ts:make-query *python* query)
         (ts:parse-string *python* source) options))

(defun check-indents (lines &optional (query *indents-query*))
  "LINES is a list of (level text); check that the text, joined, is given
those levels."
  (let ((source (format nil "~{~A~%~}" (mapcar #'second lines))))
    (is (equal (append (mapcar #'first lines) '(0))
               (indents source query))
        "Indentation of~%~A" source)))

(python-test indents
  (check-indents '((0 "class A:")
                   (1 "    def f(self):")
                   (2 "        if a:")
                   (3 "            x = [")
                   (4 "                1,")
                   (4 "                2,")
                   (3 "            ]")
                   (2 "        elif b:")
                   (3 "            pass")
                   (2 "        else:")
                   (3 "            y = f(")
                   (4 "                1)")
                   (3 "            return y")
                   (0 "z = {")
                   (1 "    1: 2,")
                   (0 "}")
                   (0 "z")))
  ;; The levels do not depend on how the text is indented now.
  (check-indents '((0 "x = f(")
                   (1 "[")
                   (2 "          1,")
                   (2 "2,")
                   (1 "      ],")
                   (1 "{")
                   (2 "3: 4}")
                   (0 "    )")
                   (0 "y = 1")))
  ;; Blank lines go by what is open above them; one after a closing bracket
  ;; is back out, and one after a return is a level less.
  (check-indents '((0 "def f():")
                   (1 "")
                   (1 "    x = [")
                   (2 "")
                   (2 "        1,")
                   (1 "    ]")
                   (1 "")
                   (1 "    return x")
                   (0 "")
                   (0 "y = 1")))
  (is (equal '(0) (indents "")))
  (is (equal '(0 0) (indents (format nil "~%"))))
  ;; A line may be left alone, or pinned to the first column.
  (is (equal '(0 1 nil nil 1 1)
             (indents (format nil "def f():~%    s = '''~%  text~%'''~%    pass~%"))))
  (is (equal '(0 1 0 1)
             (indents (format nil "def f():~%    x = [1,~%  2]~%")
                      "(function_definition) @indent.begin (list) @indent.ignore")))
  (is (equal '(0 0 1)
             (indents (format nil "def f():~%    pass~%")
                      "(function_definition) @indent.begin (pass_statement) @indent.zero"))))

(python-test indents-options
  ;; A node on a single line does not indent, unless it is told to.
  (is (equal '(0 0 0) (indents (format nil "x = [1]~%y~%") "(list) @indent.begin
                                                          \"]\" @indent.end")))
  (is (equal '(0 1 0) (indents (format nil "x = [1,~%2]~%") "(list) @indent.begin
                                                            \"]\" @indent.end")))
  (is (equal '(0 1) (indents (format nil "def f(): pass~%")
                             "((function_definition) @indent.begin (#set! indent.immediate))"))
      "The line after an unfinished definition.")
  ;; Rows can be picked out.
  (let ((source (format nil "def f():~%    if a:~%        pass~%    pass~%")))
    (is (equal '(0 1 2 1 1) (indents source)))
    (is (equal '(1 2) (indents source *indents-query* :start-row 1 :end-row 3)))
    (is (equal '(1 1) (indents source *indents-query* :start-row 3 :end-row 99)))
    (let ((query (ts:make-query *python* *indents-query*))
          (tree (ts:parse-string *python* source)))
      (is (= 2 (ts:line-indent query tree 2)))
      (is (= 0 (ts:line-indent query tree 0)))
      (is (null (ts:line-indent query tree 99)))
      ;; A node will do for the tree, and so will another encoding.
      (is (equal '(0 1 2 1 1)
                 (ts:tree-indents query (find-node (ts:tree-root-node tree) "block"))))
      (is (equal '(0 1 2 1 1)
                 (ts:tree-indents query (ts:parse-string *python* source
                                                         :encoding :utf-16le))))
      (is (equal '(0 1 2 1 1)
                 (ts:tree-indents query (ts:parse-string
                                         *python*
                                         (substitute-if #\Tab (lambda (c) (char= c #\Space))
                                                        source)))))
      (signals ts:missing-source
        (ts:tree-indents query (ts:parse-input *python* (chunk-reader source 100)))))))

;;; Updating highlights, at random
;;;
;;; A long run of random edits, each followed by an update that is compared
;;; with highlighting the new text from scratch.

(defparameter *random-snippets*
  #("x" " " "(" ")" "'" "\"" "#" ":" "= 1" "print" "A" "[" "]" "return "
    "py('" "')" "a" "\\n" "TODO"
    #.(format nil "~%") #.(format nil "def f(a):~%    ") #.(format nil "b = a~%")))

(defun random-updates (highlighter source steps seed &key (batch 1))
  "Returns the number of updates that came out wrong and the fraction of the
text that was highlighted afresh."
  (let* ((state (sb-ext:seed-random-state seed))
         (tree (ts:parse-string *python* source))
         (spans (ts:highlight-tree highlighter tree))
         (wrong 0) (fresh 0) (total 0))
    (dotimes (step steps)
      (let ((edits '()))
        (dotimes (k (1+ (random batch state)))
          (let* ((position (random (1+ (length source)) state))
                 (delete (min (random 6 state) (- (length source) position)))
                 (insert (if (zerop (random 4 state))
                             ""
                             (aref *random-snippets*
                                   (random (length *random-snippets*) state)))))
            (multiple-value-bind (new edit) (edit-source source position delete insert)
              (ts:tree-edit tree edit)
              (push edit edits)
              (setf source new))))
        (let ((new-tree (ts:parse-string *python* source :old-tree tree)))
          (multiple-value-bind (new-spans start end ranges)
              (ts:update-highlights highlighter spans tree new-tree (reverse edits))
            (declare (ignore start end))
            (incf fresh (reduce #'+ ranges :key (lambda (range)
                                                  (- (cdr range) (car range)))))
            (incf total (length source))
            (let ((want (ts:highlight-tree highlighter
                                           (ts:parse-string *python* source))))
              (unless (and (equal (span-list new-spans) (span-list want))
                           (equal (mapcar #'ts:span-language new-spans)
                                  (mapcar #'ts:span-language want)))
                (incf wrong)))
            (setf tree new-tree spans new-spans)))))
    (values wrong (/ fresh (max 1 total)))))

(defparameter *random-source*
  (format nil "~{~A~}"
          (loop for i below 12
                collect (format nil "v~D = py('x = [~D, f(\"s\"), py(\"1 + ~D\")]')  # TODO ~D~%~
                                     def g~D(a, b):~%    c = a + v~D~%    return c + b~%~
                                     print(g~D(v~D, 'text ~D'))~%"
                                i i i i i i i i i))))

(defparameter *random-highlights*
  "(identifier) @variable (integer) @number (string) @string (comment) @comment
(escape_sequence) @escape [\"def\" \"return\"] @keyword
(call function: (identifier) @function)
(function_definition name: (identifier) @function)
(parameters (identifier) @variable.parameter)
((call function: (identifier) @function.builtin) (#eq? @function.builtin \"print\"))
((identifier) @constant (#match? @constant \"^[A-Z]+$\"))")

(defparameter *self-injection*
  "((call function: (identifier) @_f
        arguments: (argument_list (string (string_content) @injection.content)))
  (#eq? @_f \"py\") (#set! injection.self))")

(python-test update-highlights-at-random
  (flet ((check (steps seed &rest arguments)
           (let ((highlighter (apply #'ts:make-highlighter *python*
                                     (loop for (key value) on arguments by #'cddr
                                           unless (eq key :batch)
                                             append (list key value)))))
             (multiple-value-bind (wrong fraction)
                 (random-updates highlighter *random-source* steps seed
                                 :batch (getf arguments :batch 1))
               (is (zerop wrong) "~D of ~D updates were wrong with ~S"
                   wrong steps arguments)
               fraction))))
    ;; Plain highlighting touches little of the text.
    (is (< (check 300 1 :highlights *random-highlights*) 1/5))
    (check 100 2 :highlights *random-highlights* :batch 4)
    ;; Local names, with and without hoisting.
    (let ((highlights (concatenate 'string *random-highlights*
                                   "((identifier) @variable.global (#is-not? local))")))
      (is (< (check 250 3 :highlights highlights :locals *hoist-query*) 1/2))
      (check 250 4 :highlights highlights :locals *hoist-query* :hoist t)
      (check 100 5 :highlights highlights :locals *hoist-query* :hoist '("function")
                   :batch 3)
      ;; Injections, nested, alone and with everything else.
      (is (< (check 250 6 :highlights *random-highlights* :injections *self-injection*)
             1/2))
      (check 250 7 :highlights highlights :locals *hoist-query* :hoist '("function")
                   :injections *self-injection*)
      (check 100 8 :highlights highlights :locals *hoist-query*
                   :injections *self-injection* :batch 3)
      (check 150 9 :highlights *random-highlights*
                   :injections "((call function: (identifier) @_f
                                       arguments: (argument_list
                                                   (string (string_content)
                                                           @injection.content)))
                                 (#eq? @_f \"py\") (#set! injection.self)
                                 (#set! injection.combined))"))
    ;; Predicates on nodes larger than a token.
    (check 250 10 :highlights "(string) @string (identifier) @variable
                               ((string) @string.todo (#match? @string.todo \"TODO\"))
                               ((comment) @comment.todo (#match? @comment.todo \"TODO\"))
                               ((function_definition) @function.printing
                                (#match? @function.printing \"print\"))
                               ((expression_statement) @statement.py
                                (#not-match? @statement.py \"py\"))")))

(python-test highlight-remembers
  ;; The trees of injected text are kept with the tree and used again.
  (let* ((highlighter (ts:make-highlighter *python*
                                           :highlights "(integer) @number (string) @string"
                                           :injections *self-injection*))
         (source "a = py('1 + 2'); b = py('3')")
         (tree (ts:parse-string *python* source)))
    (flet ((layers ()
             (ts::all-layers (cdr (assoc highlighter (ts::%tree-highlightings tree))))))
      (ts:highlight-tree highlighter tree :end-byte 10)
      (is (= 1 (length (layers))))
      (let ((first (ts::layer-tree (first (layers)))))
        (ts:highlight-tree highlighter tree)
        (is (= 2 (length (layers))))
        (is (member first (mapcar #'ts::layer-tree (layers))))
        (ts:highlight-tree highlighter tree)
        (is (= 2 (length (layers)))))
      ;; After an edit elsewhere the injected tree is the same one, moved.
      (let ((second (ts::layer-tree (find 25 (layers)
                                          :key (lambda (layer)
                                                 (ts:range-start-byte
                                                  (first (ts::layer-ranges layer)))))))
            (spans (ts:highlight-tree highlighter tree)))
        (multiple-value-bind (new edit) (edit-source source 0 1 "long")
          (ts:tree-edit tree edit)
          (let* ((new-tree (ts:parse-string *python* new :old-tree tree))
                 (new-spans (ts:update-highlights highlighter spans tree new-tree edit))
                 (state (cdr (assoc highlighter (ts::%tree-highlightings new-tree))))
                 (moved (find 28 (ts::all-layers state)
                              :key (lambda (layer)
                                     (ts:range-start-byte
                                      (first (ts::layer-ranges layer)))))))
            (is (equal (span-list (ts:highlight-tree highlighter
                                                     (ts:parse-string *python* new)))
                       (span-list new-spans)))
            (is (not (null moved)))
            (is (eq second (ts::layer-tree moved)))
            (is (string= "3" (ts:node-text (ts:tree-root-node (ts::layer-tree moved)))))))))
    ;; A copy of a tree starts with nothing remembered.
    (is (null (ts::%tree-highlightings (ts:tree-copy tree))))))

(python-test highlight-themes
  (let* ((highlighter (ts:make-highlighter
                       *python* :highlights "(integer) @number
                                             (call function: (identifier) @function.method)"))
         (tree (ts:parse-string *python* "f(1)"))
         (escape (code-char 27)))
    ;; The other terminal theme has styles of its own.
    (is (string= (format nil "~C[38;5;75mf~C[0m(~C[38;5;173m1~C[0m)"
                         escape escape escape escape)
                 (with-output-to-string (stream)
                   (ts:write-highlighted-ansi highlighter tree :stream stream
                                              :theme ts:*ansi-theme-256*)))))
  ;; A stylesheet: general names first, each reaching the names under it.
  (let ((css (with-output-to-string (stream)
               (ts:write-highlight-stylesheet
                :stream stream
                :theme '(("function.builtin" . "font-weight: bold")
                         ("function" . "color: blue")
                         ("comment" . "color: grey"))))))
    (is (string= (format nil ".ts-function, [class^=\"ts-function-\"] { color: blue; }~%~
                              .ts-comment, [class^=\"ts-comment-\"] { color: grey; }~%~
                              .ts-function-builtin, [class^=\"ts-function-builtin-\"] ~
                              { font-weight: bold; }~%")
                 css)))
  (is (search ".hl-keyword, [class^=\"hl-keyword-\"] {"
              (with-output-to-string (stream)
                (ts:write-highlight-stylesheet :stream stream :class-prefix "hl-"))))
  ;; Every theme has a style for the common names.
  (dolist (theme (list ts:*ansi-theme* ts:*ansi-theme-256* ts:*html-theme*
                       ts:*html-theme-dark*))
    (dolist (name '("comment" "string" "number" "keyword" "function" "type"))
      (is (stringp (cdr (assoc name theme :test #'string=)))))))

;;; ---------------------------------------------------------------------------
;;; Threads
;;;
;;; Languages, queries and highlighters are shared between threads; parsers,
;;; cursors and trees belong to one thread at a time.

(defun in-threads (count function)
  "Call FUNCTION with a thread number in COUNT threads at once.  Returns the
list of their results; an error in a thread is returned as its result."
  (let* ((gate (bt2:make-semaphore))
         (threads (loop for i below count
                        collect (let ((i i))
                                  (bt2:make-thread
                                   (lambda ()
                                     (bt2:wait-on-semaphore gate)
                                     (handler-case (funcall function i)
                                       (error (condition) condition)))
                                   :name (format nil "tree-sitter test ~D" i))))))
    (bt2:signal-semaphore gate :count count)
    (mapcar #'bt2:join-thread threads)))

(python-test threads-share-languages-and-queries
  (let* ((query (ts:make-query *python* "((identifier) @id (#match? @id \"^[a-z]+[0-9]$\"))
                                         (integer) @number"))
         (highlighter (ts:make-highlighter
                       *python*
                       :highlights *random-highlights*
                       :locals *hoist-query*
                       :injections *self-injection*))
         (tags (ts:make-query *python* *tags-query*))
         (source *random-source*)
         (expected (let ((tree (ts:parse-string *python* source)))
                     (list (ts:node-string (ts:tree-root-node tree))
                           (capture-texts (ts:query-captures query (ts:tree-root-node tree)))
                           (span-list (ts:highlight-tree highlighter tree))
                           (tag-list (ts:tree-tags tags tree)))))
         (results (in-threads
                   8
                   (lambda (i)
                     (declare (ignore i))
                     (loop repeat 12
                           always (ts:with-freeing ((parser (ts:make-parser *python*)))
                                    (let ((tree (ts:parse-string parser source)))
                                      (equal expected
                                             (list (ts:node-string (ts:tree-root-node tree))
                                                   (capture-texts (ts:query-captures query (ts:tree-root-node tree)))
                                                   (span-list (ts:highlight-tree highlighter tree))
                                                   (tag-list (ts:tree-tags tags tree)))))))))))
    (is (equal (make-list 8 :initial-element t) results))))

(python-test threads-copy-trees
  ;; One tree is not for two threads, but its copies are.
  (let* ((tree (ts:parse-string *python* *random-source*))
         (expected (ts:node-string (ts:tree-root-node tree)))
         (highlighter (ts:make-highlighter *python* :highlights *random-highlights*
                                                    :injections *self-injection*))
         (spans (span-list (ts:highlight-tree highlighter tree)))
         (copies (loop repeat 8 collect (ts:tree-copy tree)))
         (results (in-threads
                   8
                   (lambda (i)
                     (let ((copy (nth i copies)))
                       (loop repeat 10
                             always (and (string= expected
                                                  (ts:node-string (ts:tree-root-node copy)))
                                         (equal spans
                                                (span-list (ts:highlight-tree highlighter
                                                                              copy))))))))))
    (is (equal (make-list 8 :initial-element t) results))))

(python-test threads-updates
  ;; Each thread edits and re-highlights a document of its own, with the
  ;; highlighter shared.
  (let* ((highlighter (ts:make-highlighter
                       *python*
                       :highlights (concatenate 'string *random-highlights*
                                                "((identifier) @variable.global (#is-not? local))")
                       :locals *hoist-query* :hoist '("function")
                       :injections *self-injection*))
         (results (in-threads
                   6
                   (lambda (i)
                     (random-updates highlighter *random-source* 40 (+ 100 i))))))
    (is (equal (make-list 6 :initial-element 0) results))))

(python-test threads-loading-and-registering
  ;; Loading a language, finding a highlighter and defining predicates from
  ;; many threads at once.
  (let ((ts::*highlighters* (make-hash-table :test 'equal))
        (ts:*query-directories* (list (uiop:pathname-parent-directory-pathname
                                       (python-query-directory)))))
    (let ((results (in-threads
                    8
                    (lambda (i)
                      (list (ts:load-language "python")
                            (ts:find-highlighter "python")
                            (progn
                              (eval `(ts:define-predicate ,(format nil "thread-~D?" i)
                                         (match &rest arguments)
                                       (declare (ignore match arguments))
                                       t))
                              (ts:query-captures
                               (ts:make-query *python*
                                              (format nil "((integer) @n (#thread-~D? @n) (#match? @n \"^[0-9]~D*$\"))" i i))
                               (root "x = 1"))
                              t))))))
      (is (every #'listp results) "~S" results)
      (is (every (lambda (result) (eq *python* (first result))) results))
      ;; Everyone got the same highlighter: it was loaded once.
      (is (typep (second (first results)) 'ts:highlighter))
      (is (every (lambda (result) (eq (second (first results)) (second result)))
                 results))))
  (dotimes (i 8)
    (remhash (format nil "thread-~D?" i) ts:*predicate-handlers*)))

(python-test threads-free
  ;; Freeing the same objects from many threads at once frees them once.
  (let* ((objects (loop repeat 200
                        collect (ts:make-parser *python*)
                        collect (ts:parse-string *python* "x = 1")
                        collect (ts:make-query *python* "(integer) @n")))
         (results (in-threads 8 (lambda (i)
                                  (declare (ignore i))
                                  (mapc #'ts:free objects)
                                  t))))
    (is (equal (make-list 8 :initial-element t) results))
    (signals ts:use-after-free (ts:tree-root-node (second objects)))))

(python-test threads-loggers-and-garbage
  ;; Parsers with loggers come and go in every thread while the collector
  ;; runs.
  (let ((results (in-threads
                  6
                  (lambda (i)
                    (let ((messages 0))
                      (dotimes (k 30)
                        (let ((parser (ts:make-parser *python*)))
                          (setf (ts:parser-logger parser)
                                (lambda (type message)
                                  (declare (ignore type message))
                                  (incf messages)))
                          (ts:parse-string parser "x = [1, 2]")
                          (when (zerop (mod (+ i k) 7))
                            (trivial-garbage:gc :full t))))
                      (plusp messages))))))
    (is (equal (make-list 6 :initial-element t) results))))

;;; ---------------------------------------------------------------------------
;;; Predicates in the manner of Neovim

(test lua-patterns
  (flet ((found (pattern text) (ts::text-matches-lua-pattern-p text pattern)))
    (is (found "^else" "else:"))
    (is (not (found "^else" " else")))
    (is (found "%d+$" "abc123"))
    (is (not (found "%d+$" "123abc")))
    (is (found "^%s*%-%-" "  -- note"))
    ;; A dot is any character at all, and - is the shortest repetition.
    (is (found "a.-b" (format nil "a~%b")))
    (is (found "^[%w_]+$" "foo_bar1"))
    (is (not (found "^[%w_]+$" "foo bar")))
    (is (found "^[^%s]+$" "abc"))
    (is (not (found "^[^%s]+$" "a c")))
    (is (found "%.py$" "x.py"))
    (is (not (found "%.py$" "xapy")))
    (is (found "^%u%l+$" "Hello"))
    (is (not (found "^%u%l+$" "hello")))
    (is (found "%S" "a"))
    (is (not (found "^%S" " a")))
    (is (found "^%x+$" "c0ffee"))
    (is (not (found "^%x+$" "coffee")))
    (is (found "^%p$" "!"))
    (is (not (found "^%p$" "a")))
    ;; What means something in a regular expression but not in Lua.
    (is (found "a{2}|" "xa{2}|"))
    (is (not (found "a{2}|" "aa")))
    (is (found "x$y" "x$y"))
    (is (found "a^" "a^"))
    (is (found "\\d" "a\\d"))
    ;; Sets.
    (is (found "^[]]$" "]"))
    (is (found "^[a%-z]$" "-"))
    (is (not (found "^[a%-z]$" "m")))
    (is (found "^[a-c]$" "b"))
    (is (not (found "^[a-c]$" "d")))
    (is (found "^[%S]$" "a"))
    ;; Captures and references to them.
    (is (found "^(%a+)=%1$" "ab=ab"))
    (is (not (found "^(%a+)=%1$" "ab=cd")))
    ;; The end is the very end, not before a last newline.
    (is (not (found "a$" (format nil "a~%"))))
    ;; A pattern that cannot be read lets everything through.
    (is (null (ts::lua-pattern-regex "%b()")))
    (is (null (ts::lua-pattern-regex "%f[%a]")))
    (is (found "%b()" "anything"))))

(python-test neovim-predicates
  (let ((root (root (format nil "def alpha(): pass~%def beta_1(): pass~%x = [alpha, 2]~%"))))
    (flet ((texts (query)
             (mapcar #'second
                     (capture-texts (ts:query-captures (ts:make-query *python* query)
                                                       root)))))
      (is (equal '("alpha" "alpha")
                 (texts "((identifier) @i (#lua-match? @i \"^al\"))")))
      (is (equal '("beta_1" "x")
                 (texts "((identifier) @i (#not-lua-match? @i \"^al\"))")))
      (is (equal '("beta_1") (texts "((identifier) @i (#lua-match? @i \"_%d$\"))")))
      (is (equal '("alpha" "beta_1" "alpha")
                 (texts "((identifier) @i (#contains? @i \"lph\" \"eta\"))")))
      (is (equal '("alpha" "beta_1")
                 (texts "((identifier) @i (#has-parent? @i function_definition))")))
      (is (equal '("x" "alpha")
                 (texts "((identifier) @i (#not-has-parent? @i function_definition))")))
      (is (equal '("alpha") (texts "((identifier) @i (#has-ancestor? @i list))")))
      (is (equal '("alpha" "beta_1" "x")
                 (texts "((identifier) @i (#not-has-ancestor? @i list))")))
      (is (equal '("x" "alpha")
                 (texts "((identifier) @i (#has-ancestor? @i assignment list))"))))))

;;; ---------------------------------------------------------------------------
;;; Indentation that lines up

(defparameter *align-query*
  "[(function_definition) (if_statement)] @indent.begin
   ((argument_list) @indent.align
     (#set! indent.open_delimiter \"(\") (#set! indent.close_delimiter \")\"))
   ((parameters) @indent.align
     (#set! indent.open_delimiter \"(\") (#set! indent.close_delimiter \")\"))
   ((parameters) @indent.align
     (#lua-match? @indent.align \"[^\\n ]%)$\")
     (#set! indent.open_delimiter \"(\") (#set! indent.close_delimiter \")\")
     (#set! indent.avoid_last_matching_next 1))
   ((list) @indent.align
     (#set! indent.open_delimiter \"[\") (#set! indent.close_delimiter \"]\")
     (#set! indent.increment 2))
   (ERROR \"(\" @indent.align
     (#set! indent.open_delimiter \"(\") (#set! indent.close_delimiter \")\") . (_))
   [\")\" \"]\"] @indent.branch")

(defun columns (source &optional (query *align-query*) &rest options)
  (apply #'indents source query :width 4 options))

(python-test indent-align
  ;; What follows the opening delimiter sets the column.
  (is (equal '(0 4 0 0) (columns (format nil "foo(1,~%    2)~%x = 1~%"))))
  (is (equal '(0 (:column 4) 0 0) (indents (format nil "foo(1,~%    2)~%x = 1~%")
                                           *align-query*)))
  (is (equal '(0 12 0) (columns (format nil "result = fn(1,~%2)~%"))))
  ;; A closing delimiter on a line of its own lines up as well.
  (is (equal '(0 4 4 0) (columns (format nil "foo(1,~%    2~%    )~%"))))
  ;; Nothing after the opening delimiter: one level in, and the closing one
  ;; back out.
  (is (equal '(0 4 4 0 0 0)
             (columns (format nil "foo(~%    1,~%    2~%)~%x = 1~%"))))
  (is (equal '(0 1 1 0 0 0)
             (indents (format nil "foo(~%    1,~%    2~%)~%x = 1~%") *align-query*)))
  ;; Lines after the node are not its concern, blank ones included.
  (is (equal '(0 4 0 0 0 0) (columns (format nil "foo(~%    1~%)~%~%x = 1~%"))))
  (is (equal '(0 4 0 0) (columns (format nil "foo(1,~%    2)~%~%"))))
  ;; A blank line inside goes where the next argument would.
  (is (equal '(0 4 4 0) (columns (format nil "foo(1,~%~%    2)~%"))))
  ;; Inside other indentation.
  (is (equal '(0 4 8 4 8 4 4)
             (columns (format nil "def f():~%    foo(1,~%        2)~%    bar(~%        3~%    )~%"))))
  ;; indent.increment.
  (is (equal '(0 6 0) (columns (format nil "x = [1,~%      2]~%"))))
  ;; One line is no concern of alignment.
  (is (equal '(0 0 0) (columns (format nil "foo(1, 2)~%bar([3])~%")))))

(python-test indent-align-closing-line
  ;; The line that closes the parameters is pushed in when it would sit
  ;; where the body goes.
  (is (equal '(0 8 4 4) (columns (format nil "def f(~%        a):~%    pass~%"))))
  ;; That takes the width of a level; without it the property is passed over.
  (is (equal '(0 1 1 1) (indents (format nil "def f(~%        a):~%    pass~%")
                                 *align-query*)))
  ;; Not when it is clear of the body already.
  (is (equal '(0 6 4 4) (columns (format nil "def f(a,~%      b):~%    pass~%"))))
  ;; Nor for a closing delimiter on its own line.
  (is (equal '(0 4 0 4 4) (columns (format nil "def f(~%    a~%):~%    pass~%"))))
  ;; The earlier lines are not pushed in.
  (is (equal '(0 4 8 4 4) (columns (format nil "def f(~%    a,~%        b):~%    pass~%")))))

(python-test indent-align-details
  ;; Without delimiters the node itself stands for both, and nothing says
  ;; that the line after it is past its end.
  (is (equal '(0 5 5) (columns (format nil "x = [1,~%     2]~%") "(list) @indent.align")))
  (is (equal '(0 5 0) (columns (format nil "x = [1,~%     2]~%")
                               "((list) @indent.align
                                 (#set! indent.close_delimiter \"]\"))")))
  ;; Of two patterns for one node the later one in the query counts.
  (is (equal '(0 7 7)
             (columns (format nil "x = [1,~%2]~%")
                      "((list) @indent.align (#set! indent.open_delimiter \"[\"))
                       ((list) @indent.align (#set! indent.open_delimiter \"[\")
                                             (#set! indent.increment 3))")))
  (is (equal '(0 5 5)
             (columns (format nil "x = [1,~%2]~%")
                      "((list) @indent.align (#set! indent.open_delimiter \"[\")
                                             (#set! indent.increment 3))
                       ((list) @indent.align (#set! indent.open_delimiter \"[\"))")))
  ;; A predicate chooses between them.
  (let ((query "((list) @indent.align (#set! indent.open_delimiter \"[\"))
                ((list) @indent.align (#lua-match? @indent.align \"^%[a\")
                                      (#set! indent.open_delimiter \"[\")
                                      (#set! indent.increment 3))"))
    (is (equal '(0 7 7) (columns (format nil "x = [a,~%2]~%") query)))
    (is (equal '(0 5 5) (columns (format nil "x = [b,~%2]~%") query))))
  ;; A delimiter that the node does not have leaves the line alone.
  (is (equal '(0 0 0)
             (columns (format nil "x = [1,~%2]~%")
                      "((list) @indent.align (#set! indent.open_delimiter \"{\"))")))
  ;; A bracket that was never closed.
  (is (equal '(0 4) (columns (format nil "foo(1,~%"))))
  (is (equal '(0 4 4) (columns (format nil "foo(1,~%    2,~%"))))
  ;; Columns are counted in code units.
  (let* ((source (format nil "foo(1,~%    2)~%"))
         (query (ts:make-query *python* *align-query*)))
    (is (equal '(0 4 0)
               (ts:tree-indents query (ts:parse-string *python* source
                                                       :encoding :utf-16le)
                                :width 4)))
    (is (equal '(0 4 0)
               (ts:tree-indents query (ts:parse-string *python* source
                                                       :encoding :utf-16be)
                                :width 4)))
    (is (eql 4 (ts:line-indent query (ts:parse-string *python* source) 1 :width 4)))
    (is (equal '(:column 4)
               (ts:line-indent query (ts:parse-string *python* source) 1)))))

(python-test indent-width
  ;; With a width the levels come out as columns.
  (let ((source (format nil "class A:~%    def f(self):~%        return [~%            1,~%        ]~%")))
    (is (equal '(0 1 2 3 2 0) (indents source)))
    (is (equal '(0 4 8 12 8 0) (indents source *indents-query* :width 4)))
    (is (equal '(0 2 4 6 4 0) (indents source *indents-query* :width 2)))
    (is (equal '(4 6) (indents source *indents-query* :width 2 :start-row 2 :end-row 4))))
  ;; A line to leave alone stays NIL.
  (is (equal '(0 4 nil nil 4 4)
             (indents (format nil "def f():~%    s = '''~%  text~%'''~%    pass~%")
                      *indents-query* :width 4))))

;;; ---------------------------------------------------------------------------
;;; Text objects

(defparameter *objects-query*
  "(function_definition body: (block) @function.inner) @function.outer
   (class_definition body: (block) @class.inner) @class.outer
   (parameters (identifier) @parameter.inner)
   ((parameters \",\" @_comma . (identifier) @_name)
    (#make-range! \"parameter.outer\" @_comma @_name))
   ((comment) @comment.inner @comment.outer (#offset! @comment.inner 0 2 0 0))
   (block (_) @statement.outer)
   (module (import_statement)+ @imports)")

(defparameter *objects-source*
  (format nil "import a, b, c~%import d~%class K:~%    def m(self, x):   # go~%        return x~%def top(p, q):~%    pass~%"))

(defun objects-fixture ()
  (values (ts:make-query *python* *objects-query*)
          (ts:parse-string *python* *objects-source*)))

(defun object-texts (objects tree)
  (mapcar (lambda (object) (ts:text-object-text object tree)) objects))

(defun at (text &optional (source *objects-source*))
  (search text source))

(python-test text-objects
  (multiple-value-bind (query tree) (objects-fixture)
    (flet ((texts (name &rest options)
             (object-texts (apply #'ts:tree-text-objects query tree :name name options)
                           tree)))
      (is (equal (list (format nil "def m(self, x):   # go~%        return x")
                       (format nil "def top(p, q):~%    pass"))
                 (texts "function.outer")))
      (is (equal '("return x" "pass") (texts "function.inner")))
      (is (equal (list (format nil "class K:~%    def m(self, x):   # go~%        return x"))
                 (texts "class.outer")))
      (is (equal '("self" "x" "p" "q") (texts "parameter.inner")))
      ;; #make-range! reaches from one capture to another.
      (is (equal '(", x" ", q") (texts "parameter.outer")))
      ;; #offset! moves an end.
      (is (equal '("# go") (texts "comment.outer")))
      (is (equal '("go") (texts "comment.inner")))
      ;; Several nodes under one name make one object.
      (is (equal (list (format nil "import a, b, c~%import d")) (texts "imports")))
      (is (equal (list (format nil "def m(self, x):   # go~%        return x")
                       "return x" "pass")
                 (texts "statement.outer")))
      ;; Captures whose names begin with an underscore are not objects.
      (is (null (texts "_comma")))
      (is (null (texts "no.such")))
      ;; Several names at once, and all of them.
      (is (equal '("comment.outer" "comment.inner")
                 (mapcar #'ts:text-object-name
                         (ts:tree-text-objects query tree
                                               :name '("comment.inner" "comment.outer")))))
      (let ((all (ts:tree-text-objects query tree)))
        (is (= 18 (length all)))
        (is (every #'ts:text-object-p all))
        ;; In the order of the document, outer before inner.
        (is (equal all (sort (copy-list all)
                             (lambda (a b)
                               (or (< (ts:text-object-start-byte a)
                                      (ts:text-object-start-byte b))
                                   (and (= (ts:text-object-start-byte a)
                                           (ts:text-object-start-byte b))
                                        (> (ts:text-object-end-byte a)
                                           (ts:text-object-end-byte b))))))))
        (is (notany (lambda (object) (char= #\_ (char (ts:text-object-name object) 0)))
                    all)))
      ;; Part of the document.
      (is (equal (list (format nil "def top(p, q):~%    pass"))
                 (texts "function.outer" :start-byte (at "def top"))))
      (is (equal '("self" "x") (texts "parameter.inner" :end-byte (at "def top"))))
      ;; A node will do in place of the tree.
      (is (equal '("return x")
                 (object-texts (ts:tree-text-objects
                                query (find-node (ts:tree-root-node tree) "class_definition")
                                :name "function.inner")
                               tree))))))

(python-test text-object-details
  (multiple-value-bind (query tree) (objects-fixture)
    (flet ((one (name) (first (ts:tree-text-objects query tree :name name))))
      (let ((function (one "function.outer")))
        (is (string= "function.outer" (ts:text-object-name function)))
        (is (= (at "def m") (ts:text-object-start-byte function)))
        (is (= (+ (at "return x") 8) (ts:text-object-end-byte function)))
        (is (point= (ts:text-object-start-point function) 3 4))
        (is (point= (ts:text-object-end-point function) 4 16))
        (is (string= "function_definition"
                     (ts:node-type (ts:text-object-node function))))
        (let ((range (ts:text-object-range function)))
          (is (= (at "def m") (ts:range-start-byte range)))
          (is (= (+ (at "return x") 8) (ts:range-end-byte range)))
          (is (point= (ts:range-start-point range) 3 4)))
        (is (search "function.outer" (princ-to-string function))))
      ;; An object of several nodes, or one that was moved, is no one node.
      (is (null (ts:text-object-node (one "parameter.outer"))))
      (is (null (ts:text-object-node (one "imports"))))
      (is (null (ts:text-object-node (one "comment.inner"))))
      (is (string= "comment" (ts:node-type (ts:text-object-node (one "comment.outer")))))
      (let ((inner (one "comment.inner")))
        (is (= (+ 2 (at "# go")) (ts:text-object-start-byte inner)))
        (is (point= (ts:text-object-start-point inner) 3 24))
        (is (point= (ts:text-object-end-point inner) 3 26)))))
  ;; #make-range! with one of its captures missing.
  (let ((query (ts:make-query *python* "((parameters (identifier) @_first \",\"? @_comma)
                                         (#make-range! \"first\" @_first @_comma))"))
        (tree (ts:parse-string *python* "def f(a): pass")))
    (is (equal '("a") (object-texts (ts:tree-text-objects query tree) tree))))
  ;; #offset! to another line.
  (let ((query (ts:make-query *python* "((comment) @next (#offset! @next 1 0 1 0))"))
        (tree (ts:parse-string *python* (format nil "# ab~%xyzw~%"))))
    (let ((object (first (ts:tree-text-objects query tree))))
      (is (string= "xyzw" (ts:text-object-text object tree)))
      (is (point= (ts:text-object-start-point object) 1 0))
      (is (point= (ts:text-object-end-point object) 1 4))))
  ;; The same object found twice is one object.
  (let ((query (ts:make-query *python* "(integer) @n (integer) @n"))
        (tree (ts:parse-string *python* "x = 1")))
    (is (= 1 (length (ts:tree-text-objects query tree)))))
  ;; Text needs the source.
  (let ((query (ts:make-query *python* "(integer) @n"))
        (tree (ts:parse-input *python* (chunk-reader "x = 1" 100))))
    (let ((object (first (ts:tree-text-objects query tree))))
      (is (= 4 (ts:text-object-start-byte object)))
      (signals ts:missing-source (ts:text-object-text object tree))))
  ;; Bytes, in UTF-16 as well.
  (let ((query (ts:make-query *python* "(string) @s"))
        (tree (ts:parse-string *python* "x = 'né'" :encoding :utf-16le)))
    (let ((object (first (ts:tree-text-objects query tree))))
      (is (= 8 (ts:text-object-start-byte object)))
      (is (string= "'né'" (ts:text-object-text object tree))))))

(python-test text-object-at
  (multiple-value-bind (query tree) (objects-fixture)
    (flet ((text (object) (and object (ts:text-object-text object tree)))
           (starts-with (prefix object)
             (and object
                  (let ((text (ts:text-object-text object tree)))
                    (and (>= (length text) (length prefix))
                         (string= prefix text :end2 (length prefix)))))))
      ;; The smallest object around a position.
      (is (starts-with "def m" (ts:text-object-at query tree "function.outer" (at "return"))))
      (is (starts-with "class K" (ts:text-object-at query tree "class.outer" (at "return"))))
      (is (starts-with "def m" (ts:text-object-at query tree
                                                  '("function.outer" "class.outer")
                                                  (at "return"))))
      (is (starts-with "class K" (ts:text-object-at query tree
                                                    '("function.outer" "class.outer")
                                                    (at "class"))))
      (is (string= "x" (text (ts:text-object-at query tree "parameter.inner"
                                                (at "x):")))))
      ;; From its first byte to its last.
      (is (starts-with "def top" (ts:text-object-at query tree "function.outer"
                                                    (at "def top"))))
      (is (starts-with "def top" (ts:text-object-at query tree "function.outer"
                                                    (+ 3 (at "pass")))))
      (is (null (ts:text-object-at query tree "function.outer" (+ 4 (at "pass")))))
      ;; Nothing there, and the next one in its place.
      (is (null (ts:text-object-at query tree "function.outer" 0)))
      (is (starts-with "def m" (ts:text-object-at query tree "function.outer" 0
                                                  :lookahead t)))
      (is (null (ts:text-object-at query tree "class.outer" (at "pass") :lookahead t)))
      (is (null (ts:text-object-at query tree "no.such" 0 :lookahead t)))
      ;; Past the end of the document.
      (is (null (ts:text-object-at query tree "function.outer" 10000)))
      ;; Forwards.
      (is (starts-with "def m" (ts:next-text-object query tree "function.outer" 0)))
      (is (starts-with "def top" (ts:next-text-object query tree "function.outer"
                                                      (at "def m"))))
      (is (null (ts:next-text-object query tree "function.outer" (at "def top"))))
      (is (starts-with "def m" (ts:next-text-object query tree "function.outer"
                                                    (at "def m") :edge :end)))
      (is (starts-with "def top" (ts:next-text-object query tree "function.outer"
                                                      (at "def top") :edge :end)))
      (is (string= "p" (text (ts:next-text-object query tree "parameter.inner"
                                                  (at "x):")))))
      ;; Backwards.
      (is (starts-with "def top" (ts:previous-text-object query tree "function.outer"
                                                          (length *objects-source*))))
      (is (starts-with "def m" (ts:previous-text-object query tree "function.outer"
                                                        (at "def top"))))
      (is (null (ts:previous-text-object query tree "function.outer" (at "def m"))))
      (is (starts-with "def m" (ts:previous-text-object query tree "function.outer"
                                                        (at "pass") :edge :end)))
      (is (null (ts:previous-text-object query tree "function.outer"
                                         (at "return") :edge :end)))
      (is (string= "x" (text (ts:previous-text-object query tree "parameter.inner"
                                                      (at "p, q")))))
      (signals error (ts:next-text-object query tree "function.outer" 0 :edge :middle)))))

;;; ---------------------------------------------------------------------------
;;; Injections on their own

(defun injection-list (injections tree)
  (mapcar (lambda (injection)
            (list (ts:injection-language injection)
                  (ts:injection-text injection tree)))
          injections))

(python-test injections
  (let* ((source "ruby('puts 1'); other('x'); ruby('puts 2')")
         (tree (ts:parse-string *python* source))
         (query (ts:make-query *python* *ruby-in-python*))
         (injections (ts:tree-injections query tree)))
    (is (equal '(("ruby" "puts 1") ("ruby" "puts 2")) (injection-list injections tree)))
    (is (every #'ts:injection-p injections))
    (let ((first (first injections)))
      (is (= (search "puts 1" source) (ts:injection-start-byte first)))
      (is (= (+ 6 (search "puts 1" source)) (ts:injection-end-byte first)))
      (is (= 1 (length (ts:injection-ranges first))))
      (is (typep (first (ts:injection-ranges first)) 'ts:range))
      (is (not (ts:injection-combined-p first)))
      (is (search "ruby" (princ-to-string first))))
    ;; Part of the document, and a node in place of the tree.
    (is (equal '(("ruby" "puts 2"))
               (injection-list (ts:tree-injections query tree
                                                   :start-byte (search "other" source))
                               tree)))
    (is (equal '(("ruby" "puts 1"))
               (injection-list (ts:tree-injections query tree :end-byte 5) tree)))
    (is (equal '(("ruby" "puts 1"))
               (injection-list
                (ts:tree-injections query (ts:node-child (ts:tree-root-node tree) 0))
                tree)))
    ;; Nothing to find.
    (is (null (ts:tree-injections query (ts:parse-string *python* "x = 1"))))))

(python-test injection-languages
  (flet ((found (query source &rest options)
           (let ((tree (ts:parse-string *python* source)))
             (injection-list (apply #'ts:tree-injections
                                    (ts:make-query *python* query) tree options)
                             tree))))
    ;; The language named by a node, as it is and lowered.
    (let ((pattern "(call arguments: (argument_list
                      . (string (string_content) @injection.language)
                      (string (string_content) @injection.content)))"))
      (is (equal '(("RUBY" "puts 1")) (found pattern "run('RUBY', 'puts 1')")))
      (is (equal '(("ruby" "puts 1"))
                 (found (format nil "(~A (#downcase! @injection.language))" pattern)
                        "run('RUBY', 'puts 1')"))))
    ;; The language of the document, and the one it is injected into.
    (is (equal '(("python" "y = 1"))
               (found "((string (string_content) @injection.content)
                        (#set! injection.self))"
                      "x = 'y = 1'")))
    (let ((pattern "((string (string_content) @injection.content)
                     (#set! injection.parent))"))
      (is (equal '(("python" "y = 1")) (found pattern "x = 'y = 1'")))
      (is (equal '(("html" "y = 1")) (found pattern "x = 'y = 1'" :parent "html"))))
    ;; No language, no injection.
    (is (null (found "(string (string_content) @injection.content)" "x = 'y'")))
    (is (null (found "((string) @s (#set! injection.language \"ruby\"))" "x = 'y'")))
    ;; The text of the children is left out unless asked for.
    (is (null (found "((string) @injection.content (#set! injection.language \"ruby\"))"
                     "x = 'ab'")))
    (is (equal '(("ruby" "'ab'"))
               (found "((string) @injection.content
                        (#set! injection.language \"ruby\")
                        (#set! injection.include-children))"
                      "x = 'ab'")))))

(python-test injection-combined
  (let* ((source (format nil "a = 'x = 1'~%b = 'y = x'~%"))
         (tree (ts:parse-string *python* source))
         (query (ts:make-query *python* "((string (string_content) @injection.content)
                                          (#set! injection.language \"ruby\")
                                          (#set! injection.combined))"))
         (injections (ts:tree-injections query tree)))
    (is (= 1 (length injections)))
    (let ((injection (first injections)))
      (is (ts:injection-combined-p injection))
      (is (= 2 (length (ts:injection-ranges injection))))
      (is (string= "x = 1y = x" (ts:injection-text injection tree)))
      (is (= (search "x = 1" source) (ts:injection-start-byte injection)))
      (is (= (+ 5 (search "y = x" source)) (ts:injection-end-byte injection)))
      (is (search "2 ranges" (princ-to-string injection))))
    ;; All of its pieces come with it, whichever part is asked for.
    (let ((part (ts:tree-injections query tree :start-byte (search "b =" source))))
      (is (= 1 (length part)))
      (is (= 2 (length (ts:injection-ranges (first part))))))))

(python-test injection-parse
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      (let* ((source "ruby('puts 1'); x = 2")
             (tree (ts:parse-string *python* source))
             (query (ts:make-query *python* *ruby-in-python*))
             (injection (first (ts:tree-injections query tree)))
             (injected (ts:parse-injection injection tree)))
        (is (typep injected 'ts:tree))
        (is (eq *ruby* (ts:tree-language injected)))
        (let ((root (ts:tree-root-node injected)))
          (is (string= "program" (ts:node-type root)))
          (is (not (ts:node-has-error-p root)))
          ;; Positions are positions in the document.
          (let ((integer (find-node root "integer")))
            (is (= (search "1" source) (ts:node-start-byte integer)))
            (is (string= "1" (ts:node-text integer)))))
        ;; The language can be given.
        (is (eq *ruby* (ts:tree-language
                        (ts:parse-injection injection tree :language "ruby"))))
        (is (eq *python* (ts:tree-language
                          (ts:parse-injection injection tree :language *python*))))
        ;; A language there is no grammar for.
        (let ((unknown (first (ts:tree-injections
                               (ts:make-query *python*
                                              "((string (string_content) @injection.content)
                                                (#set! injection.language \"no-such-language\"))")
                               tree))))
          (is (string= "no-such-language" (ts:injection-language unknown)))
          (is (null (ts:parse-injection unknown tree))))
        ;; Text in several pieces is one tree.
        (let* ((source (format nil "a = 'x = 1'~%b = 'y = x'~%"))
               (tree (ts:parse-string *python* source))
               (combined (first (ts:tree-injections
                                 (ts:make-query *python*
                                                "((string (string_content) @injection.content)
                                                  (#set! injection.language \"ruby\")
                                                  (#set! injection.combined))")
                                 tree)))
               (injected (ts:parse-injection combined tree)))
          (is (equal '("x" "y" "x")
                     (mapcar #'second
                             (capture-texts (ts:query-captures
                                             (ts:make-query *ruby* "(identifier) @i")
                                             (ts:tree-root-node injected)))))))
        ;; The source is needed.
        (let ((bare (ts:parse-input *python* (chunk-reader source 100))))
          (signals ts:missing-source
            (ts:parse-injection (first (ts:tree-injections query bare)) bare))))))

(python-test injection-parse-again
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      (let* ((source "ruby('puts 1 + 2'); x = 3")
             (query (ts:make-query *python* *ruby-in-python*))
             (tree (ts:parse-string *python* source))
             (injected (ts:parse-injection (first (ts:tree-injections query tree)) tree)))
        (multiple-value-bind (new-source edit)
            (edit-source source (search "2" source) 1 "40")
          (ts:tree-edit tree edit)
          (ts:tree-edit injected edit)
          (let* ((new-tree (ts:parse-string *python* new-source :old-tree tree))
                 (injection (first (ts:tree-injections query new-tree)))
                 (again (ts:parse-injection injection new-tree :old-tree injected))
                 (fresh (ts:parse-injection injection new-tree)))
            (is (string= "puts 1 + 40" (ts:injection-text injection new-tree)))
            (is (equal (ts:node-sexp (ts:tree-root-node fresh))
                       (ts:node-sexp (ts:tree-root-node again))))
            (is (equal '("1" "40")
                       (mapcar #'second
                               (capture-texts (ts:query-captures
                                               (ts:make-query *ruby* "(integer) @n")
                                               (ts:tree-root-node again))))))
            ;; The old tree was put to use: nothing but the number differs.
            (is (null (ts:tree-changed-ranges injected again))))))))

(python-test injected-trees
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      (let* ((source "ruby('eval \"x = 1\"'); ruby('puts 2')")
             (tree (ts:parse-string *python* source))
             (query (ts:make-query *python* *ruby-in-python*))
             (ruby-query (ts:make-query *ruby* "((string (string_content) @injection.content)
                                                (#set! injection.language \"python\"))")))
        (flet ((found (&rest options)
                 (loop for (injection . injected)
                         in (apply #'ts:injected-trees query tree options)
                       collect (list (ts:language-name (ts:tree-language injected))
                                     (ts:injection-text injection tree)))))
          ;; One level.
          (is (equal '(("ruby" "eval \"x = 1\"") ("ruby" "puts 2")) (found)))
          ;; What is injected into the injected, right after it.
          (is (equal '(("ruby" "eval \"x = 1\"") ("python" "x = 1") ("ruby" "puts 2"))
                     (found :queries (lambda (language)
                                       (and (eq language *ruby*) ruby-query)))))
          ;; Languages that are not wanted, or not known.
          (is (null (found :languages (constantly nil))))
          (is (equal '(("python" "eval \"x = 1\"") ("python" "puts 2"))
                     (found :languages (constantly *python*))))
          ;; Part of the document.
          (is (equal '(("ruby" "puts 2"))
                     (found :start-byte (search "ruby('puts" source)))))
        ;; The trees are trees of the document.
        (let ((inner (cdr (second (ts:injected-trees
                                   query tree
                                   :queries (lambda (language)
                                              (and (eq language *ruby*) ruby-query)))))))
          (is (eq *python* (ts:tree-language inner)))
          (is (= (search "x = 1" source)
                 (ts:node-start-byte (find-node (ts:tree-root-node inner) "identifier"))))))))

(python-test injected-trees-depth
  ;; A language injected into itself comes to an end.
  (let* ((query (ts:make-query *python* "((string (string_content) @injection.content)
                                          (#set! injection.self))"))
         (source "a = \"b = 'c = 1'\"")
         (tree (ts:parse-string *python* source)))
    (flet ((texts (limit)
             (let ((ts:*injection-depth-limit* limit))
               (mapcar (lambda (entry) (ts:injection-text (car entry) tree))
                       (ts:injected-trees query tree :queries (constantly query))))))
      (is (equal '("b = 'c = 1'" "c = 1") (texts 8)))
      (is (equal '("b = 'c = 1'" "c = 1") (texts 2)))
      (is (equal '("b = 'c = 1'") (texts 1))))
    ;; injection.parent in an injected tree is the language around it.
    (let ((parent-query (ts:make-query *python*
                                       "((string (string_content) @injection.content)
                                         (#set! injection.parent))")))
      (is (equal '("python" "python")
                 (mapcar (lambda (entry) (ts:injection-language (car entry)))
                         (ts:injected-trees query tree
                                            :queries (constantly parent-query))))))))

;;; ---------------------------------------------------------------------------
;;; Directives: #offset!, #trim!, #gsub!, #downcase!

(test lua-gsub
  (is (string= "ruby" (ts::lua-gsub "lang-ruby" "^lang%-(%w+)$" "%1")))
  (is (string= "a/b/c" (ts::lua-gsub "a.b.c" "%." "/")))
  (is (string= "heo" (ts::lua-gsub "hello" "l+" "")))
  ;; %0 is the whole match, %1 a capture and %% a percent sign.
  (is (string= "a[bb%]c" (ts::lua-gsub "abc" "(b)" "[%1%0%%]")))
  ;; A backslash is itself.
  (is (string= "a\\b" (ts::lua-gsub "a b" " " "\\")))
  ;; No match, and a pattern that cannot be read.
  (is (string= "abc" (ts::lua-gsub "abc" "x" "y")))
  (is (string= "abc" (ts::lua-gsub "abc" "%b()" "x"))))

(defun trimmed (query source &rest options)
  "The text objects of QUERY in SOURCE as lists of their text and the rows
and columns they start and end at."
  (let ((tree (apply #'ts:parse-string *python* source options)))
    (mapcar (lambda (object)
              (list (ts:text-object-text object tree)
                    (ts:point-row (ts:text-object-start-point object))
                    (ts:point-column (ts:text-object-start-point object))
                    (ts:point-row (ts:text-object-end-point object))
                    (ts:point-column (ts:text-object-end-point object))))
            (ts:tree-text-objects (ts:make-query *python* query) tree))))

(python-test trim-directive
  (let ((source (format nil "x = '''~%~%  ab  ~%cd~%~%  ~%'''~%")))
    ;; As it is.
    (is (equal (list (list (format nil "~%~%  ab  ~%cd~%~%  ~%") 0 7 6 0))
               (trimmed "(string_content) @s" source)))
    ;; On its own, the blank lines at the end go.
    (is (equal (list (list (format nil "~%~%  ab  ~%cd") 0 7 3 2))
               (trimmed "((string_content) @s (#trim! @s))" source)))
    ;; Everything.
    (is (equal (list (list (format nil "ab  ~%cd") 2 2 3 2))
               (trimmed "((string_content) @s (#trim! @s 1 1 1 1))" source)))
    ;; One thing at a time.
    (is (equal (list (list (format nil "  ab  ~%cd~%~%  ~%") 2 0 6 0))
               (trimmed "((string_content) @s (#trim! @s 1 0 0 0))" source)))
    (is (equal (list (list (format nil "~%~%  ab  ~%cd") 0 7 3 2))
               (trimmed "((string_content) @s (#trim! @s 0 0 1 0))" source)))
    (is (equal (list (list (format nil "~%~%  ab  ~%cd~%~%  ~%") 0 7 6 0))
               (trimmed "((string_content) @s (#trim! @s 0 0 0 0))" source)))
    ;; Bytes and columns of UTF-16.
    (is (equal (list (list (format nil "ab  ~%cd") 2 4 3 4))
               (trimmed "((string_content) @s (#trim! @s 1 1 1 1))" source
                        :encoding :utf-16le)))
    (is (equal (list (list (format nil "ab  ~%cd") 2 4 3 4))
               (trimmed "((string_content) @s (#trim! @s 1 1 1 1))" source
                        :encoding :utf-16be)))
    ;; Another capture's directive is not this one's.
    (is (equal (list (list (format nil "~%~%  ab  ~%cd~%~%  ~%") 0 7 6 0))
               (trimmed "((string (string_content) @s) @_t (#trim! @_t 1 1 1 1))" source))))
  ;; Spaces at either end of a line.
  (is (equal '(("ab  " 0 7 0 11))
             (trimmed "((string_content) @s (#trim! @s 0 1 0 0))" "x = '  ab  '")))
  (is (equal '(("  ab" 0 5 0 9))
             (trimmed "((string_content) @s (#trim! @s 0 0 0 1))" "x = '  ab  '")))
  (is (equal '(("ab" 0 7 0 9))
             (trimmed "((string_content) @s (#trim! @s 1 1 1 1))" "x = '  ab  '")))
  ;; Nothing to trim.
  (is (equal '(("ab" 0 5 0 7))
             (trimmed "((string_content) @s (#trim! @s 1 1 1 1))" "x = 'ab'")))
  ;; Text that is blank altogether is left as it is.
  (is (equal (list (list (format nil "~%  ~%") 0 7 2 0))
             (trimmed "((string_content) @s (#trim! @s 1 1 1 1))"
                      (format nil "x = '''~%  ~%'''"))))
  ;; Carriage returns are blank too.
  (is (equal (list (list "ab" 0 5 0 7))
             (trimmed "((string_content) @s (#trim! @s 1 1 1 1))"
                      (format nil "x = 'ab~C'" #\Return))))
  ;; With #offset!, in the order written.
  (is (equal '(("ab" 0 7 0 9))
             (trimmed "((string_content) @s (#offset! @s 0 1 0 -1) (#trim! @s 1 1 1 1))"
                      "x = '[ ab ]'")))
  ;; An offset that leaves nothing is passed over.
  (is (equal '(("ab" 0 5 0 7))
             (trimmed "((string_content) @s (#offset! @s 0 5 0 -5))" "x = 'ab'")))
  ;; Without the text there is nothing to go by.
  (let ((query (ts:make-query *python* "((string_content) @s (#trim! @s 1 1 1 1))"))
        (tree (ts:parse-input *python* (chunk-reader "x = '  ab  '" 100))))
    (let ((object (first (ts:tree-text-objects query tree))))
      (is (= 5 (ts:text-object-start-byte object)))
      (is (= 11 (ts:text-object-end-byte object)))))
  ;; A trimmed object is no longer the node.
  (let ((query (ts:make-query *python* "((string_content) @s (#trim! @s 1 1 1 1))")))
    (is (null (ts:text-object-node
               (first (ts:tree-text-objects query (ts:parse-string *python* "x = ' ab'"))))))
    (is (not (null (ts:text-object-node
                    (first (ts:tree-text-objects query
                                                 (ts:parse-string *python* "x = 'ab'")))))))))

(python-test fold-directives
  (let ((tree (ts:parse-string *python* (format nil "s = '''~%ab~%cd~%~%~%'''~%"))))
    (flet ((rows (query)
             (fold-list (ts:tree-folds (ts:make-query *python* query) tree))))
      (is (equal '((0 4)) (mapcar #'rest
                                  (rows "(string_content) @fold"))))
      ;; The blank lines at the end are not part of the fold.
      (is (equal '((0 2)) (mapcar #'rest
                                  (rows "((string_content) @fold (#trim! @fold))"))))
      (is (equal '((1 2)) (mapcar #'rest
                                  (rows "((string_content) @fold (#trim! @fold 1 1 1 1))"))))
      ;; Moved ends.
      (is (equal '((1 3)) (mapcar #'rest
                                  (rows "((string_content) @fold
                                          (#offset! @fold 1 0 -1 0))"))))
      ;; Trimmed down to one line there is nothing to fold.
      (is (null (ts:tree-folds
                 (ts:make-query *python* "((string_content) @fold (#trim! @fold))")
                 (ts:parse-string *python* (format nil "s = '''ab~%~%~%'''~%"))))))))

(python-test injection-directives
  (flet ((found (query source)
           (let ((tree (ts:parse-string *python* source)))
             (mapcar (lambda (injection)
                       (list (ts:injection-language injection)
                             (ts:injection-text injection tree)
                             (ts:injection-start-byte injection)
                             (let ((range (first (ts:injection-ranges injection))))
                               (list (ts:point-row (ts:range-start-point range))
                                     (ts:point-column (ts:range-start-point range))
                                     (ts:point-row (ts:range-end-point range))
                                     (ts:point-column (ts:range-end-point range))))))
                     (ts:tree-injections (ts:make-query *python* query) tree)))))
    ;; The content without its brackets.
    (is (equal '(("ruby" "puts 1" 6 (0 6 0 12)))
               (found "((string_content) @injection.content
                        (#offset! @injection.content 0 1 0 -1)
                        (#set! injection.language \"ruby\"))"
                      "x = '[puts 1]'")))
    ;; The content without the blank text around it.
    (is (equal '(("ruby" "puts 1" 11 (2 2 2 8)))
               (found "((string_content) @injection.content
                        (#trim! @injection.content 1 1 1 1)
                        (#set! injection.language \"ruby\"))"
                      (format nil "x = '''~%~%  puts 1~%~%'''"))))
    ;; The name of the language worked out of the text that has it.
    (let ((pattern "(call arguments: (argument_list
                      . (string (string_content) @injection.language)
                      (string (string_content) @injection.content))
                     ~A)"))
      (is (equal "LANG-Ruby"
                 (first (first (found (format nil pattern "")
                                      "run('LANG-Ruby', 'puts 1')")))))
      (is (equal "Ruby"
                 (first (first (found (format nil pattern
                                              "(#gsub! @injection.language \"^LANG%-(%w+)$\" \"%1\")")
                                      "run('LANG-Ruby', 'puts 1')")))))
      (is (equal "ruby"
                 (first (first (found (format nil pattern
                                              "(#gsub! @injection.language \"^LANG%-(%w+)$\" \"%1\")
                                               (#downcase! @injection.language)")
                                      "run('LANG-Ruby', 'puts 1')")))))
      ;; A directive for another capture does nothing here.
      (is (equal "LANG-Ruby"
                 (first (first (found (format nil pattern
                                              "(#downcase! @injection.content)")
                                      "run('LANG-Ruby', 'puts 1')"))))))
    ;; With children left out, what is left is clipped.
    (is (null (found "((string) @injection.content
                       (#offset! @injection.content 0 1 0 -1)
                       (#set! injection.language \"ruby\"))"
                     "x = 'puts 1'")))
    (is (equal '(("ruby" "puts 1" 5 (0 5 0 11)))
               (found "((string) @injection.content
                        (#offset! @injection.content 0 1 0 -1)
                        (#set! injection.language \"ruby\")
                        (#set! injection.include-children))"
                      "x = 'puts 1'")))))

(python-test injection-directives-parse
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      (let* ((source (format nil "x = '''~%~%  [puts 12]~%~%'''"))
             (tree (ts:parse-string *python* source))
             (query (ts:make-query *python*
                                   "((string_content) @injection.content
                                     (#trim! @injection.content 1 1 1 1)
                                     (#offset! @injection.content 0 1 0 -1)
                                     (#set! injection.language \"ruby\"))"))
             (injected (cdr (first (ts:injected-trees query tree))))
             (integer (find-node (ts:tree-root-node injected) "integer")))
        ;; The tree is right about where its nodes are.
        (is (not (ts:node-has-error-p (ts:tree-root-node injected))))
        (is (string= "12" (ts:node-text integer)))
        (is (= (search "12" source) (ts:node-start-byte integer)))
        (is (point= (ts:node-start-point integer) 2 8))
        ;; And the highlighter sees the same text.
        (let* ((highlighter (ts:make-highlighter
                             *python* :highlights "(string) @string"
                                      :injections query))
               (spans (ts:highlight-string highlighter source
                                           :injections (ruby-finder))))
          (is (equal '(("puts" "function") ("12" "number"))
                     (remove "string" (span-list spans source)
                             :key #'second :test #'string=)))))))

;;; ---------------------------------------------------------------------------
;;; Indentation of text in another language

(python-test indent-injected
  (if (null *ruby*)
      (skip "The Ruby grammar (libtree-sitter-ruby) is not installed.")
      (let* ((source (format nil "def f():~%    run('''~%    if a~%    b~%    end~%    ''')~%    x = 1~%"))
             (tree (ts:parse-string *python* source))
             (python-indents (ts:make-query *python* "(function_definition) @indent.begin"))
             (ruby-indents (ts:make-query *ruby* "(if) @indent.begin \"end\" @indent.branch"))
             (injections (ts:make-query *python*
                                        "((call function: (identifier) @_f
                                                arguments: (argument_list
                                                  (string (string_content) @injection.content)))
                                          (#eq? @_f \"run\")
                                          (#set! injection.language \"ruby\"))"))
             (injected (ts:injected-trees injections tree))
             (queries (lambda (language) (and (eq language *ruby*) ruby-indents))))
        ;; On its own the document knows nothing of the Ruby.
        (is (equal '(0 4 4 4 4 4 4 4) (ts:tree-indents python-indents tree :width 4)))
        ;; With it, the Ruby is indented as Ruby from where it starts.
        (is (equal '(0 4 4 8 4 4 4 4)
                   (ts:tree-indents python-indents tree :width 4
                                                        :injected injected
                                                        :queries queries)))
        (is (equal '(0 2 2 6 4 4 2 2)
                   (ts:tree-indents python-indents tree :width 2
                                                        :injected injected
                                                        :queries queries)))
        ;; In levels, from the level of the line it starts on.
        (is (equal '(0 1 1 2 1 1 1 1)
                   (ts:tree-indents python-indents tree :injected injected
                                                        :queries queries)))
        ;; One line, and a part.
        (is (eql 8 (ts:line-indent python-indents tree 3 :width 4 :injected injected
                                                         :queries queries)))
        (is (equal '(8 4)
                   (ts:tree-indents python-indents tree :width 4 :start-row 3 :end-row 5
                                                        :injected injected
                                                        :queries queries)))
        ;; A language without a query is left to the document, and so is
        ;; everything when no queries are given.
        (is (equal '(0 4 4 4 4 4 4 4)
                   (ts:tree-indents python-indents tree :width 4 :injected injected
                                                        :queries (constantly nil))))
        (is (equal '(0 4 4 4 4 4 4 4)
                   (ts:tree-indents python-indents tree :width 4 :injected injected)))
        (is (equal '(0 4 4 4 4 4 4 4)
                   (ts:tree-indents python-indents tree :width 4 :queries queries)))
        ;; The injected tree on its own, for the rows it covers.
        (is (equal '(8 4)
                   (ts:tree-indents ruby-indents (cdr (first injected))
                                    :width 4 :start-row 3 :end-row 5))))))

;;; ---------------------------------------------------------------------------
;;; The command line driver

(defun read-json (string)
  "STRING read as JSON: an object as a list (:OBJECT (key . value)...), an
array as a vector, and true, false and null as keywords.  An error if it is
not JSON, or if anything follows the value."
  (let ((i 0) (n (length string)))
    (labels ((peek () (and (< i n) (char string i)))
             (blanks () (loop while (member (peek) '(#\Space #\Newline #\Tab #\Return))
                            do (incf i)))
             (expect (char)
               (unless (eql char (peek))
                 (error "JSON: expected ~S at ~D in ~S" char i string))
               (incf i))
             (word (word value)
               (unless (and (<= (+ i (length word)) n)
                            (string= word string :start2 i :end2 (+ i (length word))))
                 (error "JSON: bad word at ~D" i))
               (incf i (length word))
               value)
             (text ()
               (expect #\")
               (with-output-to-string (out)
                 (loop for char = (or (peek) (error "JSON: unfinished string"))
                       do (incf i)
                          (cond ((char= char #\") (return))
                                ((char= char #\\)
                                 (let ((escape (char string i)))
                                   (incf i)
                                   (ecase escape
                                     (#\n (write-char #\Newline out))
                                     (#\t (write-char #\Tab out))
                                     (#\r (write-char #\Return out))
                                     ((#\" #\\ #\/) (write-char escape out))
                                     (#\u
                                      (let ((code (parse-integer string :start i
                                                                        :end (+ i 4)
                                                                        :radix 16)))
                                        (incf i 4)
                                        (when (<= #xD800 code #xDBFF)
                                          ;; The other half of a pair.
                                          (expect #\\) (expect #\u)
                                          (let ((low (parse-integer string :start i
                                                                           :end (+ i 4)
                                                                           :radix 16)))
                                            (incf i 4)
                                            (setf code (+ #x10000
                                                          (ash (- code #xD800) 10)
                                                          (- low #xDC00)))))
                                        (write-char (code-char code) out))))))
                                ((< (char-code char) 32)
                                 (error "JSON: control character in a string"))
                                (t (write-char char out))))))
             (value ()
               (blanks)
               (let ((char (peek)))
                 (cond ((eql char #\{)
                        (incf i) (blanks)
                        (if (eql (peek) #\})
                            (progn (incf i) (list :object))
                            (cons :object
                                  (loop collect (let ((key (progn (blanks) (text))))
                                                  (blanks) (expect #\:)
                                                  (cons key (value)))
                                        do (blanks)
                                        while (eql (peek) #\,)
                                        do (incf i)
                                        finally (expect #\})))))
                       ((eql char #\[)
                        (incf i) (blanks)
                        (if (eql (peek) #\])
                            (progn (incf i) (vector))
                            (coerce (loop collect (value)
                                          do (blanks)
                                          while (eql (peek) #\,)
                                          do (incf i)
                                          finally (expect #\]))
                                    'vector)))
                       ((eql char #\") (text))
                       ((eql char #\t) (word "true" :true))
                       ((eql char #\f) (word "false" :false))
                       ((eql char #\n) (word "null" :null))
                       ((and char (or (digit-char-p char) (char= char #\-)))
                        (let ((end (or (position-if-not
                                        (lambda (c) (or (digit-char-p c)
                                                        (find c "-+.eE")))
                                        string :start i)
                                       n)))
                          (prog1 (let ((*read-default-float-format* 'double-float))
                                   (read-from-string string t nil :start i :end end))
                            (setf i end))))
                       (t (error "JSON: unexpected ~S at ~D" char i))))))
      (prog1 (value)
        (blanks)
        (when (< i n) (error "JSON: something follows the value at ~D" i))))))

(defun json-get (value &rest path)
  "What is in the JSON VALUE at PATH, a list of keys and indexes."
  (dolist (step path value)
    (setf value (if (stringp step)
                    (cdr (assoc step (rest value) :test #'string=))
                    (aref value step)))))

(defun cli (&rest arguments)
  "Run the driver.  Returns its status, what it wrote and what it wrote to
standard error."
  (let* ((status nil)
         (errors (make-string-output-stream))
         (output (with-output-to-string (*standard-output*)
                   (let ((*error-output* errors))
                     (setf status (tree-sitter/cli:run arguments))))))
    (values status output (get-output-stream-string errors))))

(defun cli-json (&rest arguments)
  "Run the driver with --json.  Returns what each line of its output is as
JSON, and its status."
  (multiple-value-bind (status output) (apply #'cli (append arguments '("--json")))
    (values (mapcar #'read-json
                    (remove "" (uiop:split-string output :separator '(#\Newline))
                            :test #'string=))
            status)))

(defmacro with-source-files (bindings &body body)
  "Run BODY with each variable bound to the name of a temporary file of the
given type and text."
  (if (null bindings)
      `(progn ,@body)
      (destructuring-bind (variable type text) (first bindings)
        (let ((pathname (gensym "PATHNAME")))
          `(uiop:with-temporary-file (:pathname ,pathname :type ,type)
             (with-open-file (out ,pathname :direction :output :if-exists :supersede
                                            :external-format :utf-8)
               (write-string ,text out))
             (let ((,variable (uiop:native-namestring ,pathname)))
               (with-source-files ,(rest bindings) ,@body)))))))

(defparameter *cli-source*
  (format nil "def greet(name):~%    # hi~%    return re.match('a+', name)~%"))

(test cli-json-writer
  (flet ((written (value)
           (with-output-to-string (out) (tree-sitter/cli::write-json value out))))
    (is (string= "[]" (written '())))
    (is (string= "[1,2,3]" (written '(1 2 3))))
    (is (string= "[1,[2]]" (written (vector 1 (list 2)))))
    (is (string= "{}" (written (tree-sitter/cli::object))))
    (is (string= "{\"a\":1,\"b\":[true,false,null]}"
                 (written (tree-sitter/cli::object "a" 1 "b" '(:true :false :null)))))
    ;; A member that is to be left out.
    (is (string= "{\"a\":1}" (written (tree-sitter/cli::object "a" 1 "b" :omit))))
    ;; Strings.
    (is (string= "\"a\\\"b\\\\c\"" (written "a\"b\\c")))
    (is (string= "\"a\\nb\\tc\\r\"" (written (format nil "a~%b~Cc~C" #\Tab #\Return))))
    (is (string= "\"\\u0001\"" (written (string (code-char 1)))))
    (is (string= "\"caf\\u00e9\"" (written "café")))
    (is (string= "\"\\ud834\\udd1e\"" (written (string (code-char #x1D11E)))))
    (signals error (written :other))
    ;; What is written can be read back.
    (dolist (text (list "plain" "a\"b\\c" (format nil "l1~%l2") "café → 𝄞" ""))
      (is (string= text (read-json (written text)))))))

(test cli-usage
  (multiple-value-bind (status output) (cli "help")
    (is (= 0 status))
    (is (search "Usage:" output))
    (dolist (command '("parse" "query" "highlight" "tags" "locals" "folds" "indents"
                       "objects" "injections" "languages"))
      (is (search command output))))
  (is (= 0 (cli "--help")))
  (is (= 2 (cli)))
  (multiple-value-bind (status output errors) (cli "frobnicate")
    (is (= 2 status))
    (is (string= "" output))
    (is (search "Unknown command" errors)))
  (multiple-value-bind (status output errors) (cli "parse" "--no-such-option" "x.py")
    (declare (ignore output))
    (is (= 2 status))
    (is (search "Unknown option" errors)))
  (multiple-value-bind (status output errors) (cli "parse")
    (declare (ignore output))
    (is (= 2 status))
    (is (search "FILE" errors)))
  (is (= 2 (cli "parse" "--language")))
  (is (= 2 (cli "languages" "extra"))))

(python-test cli-parse
  (with-source-files ((good "py" *cli-source*)
                      (bad "py" (format nil "x = (1 +~%")))
    ;; The tree, three ways.
    (multiple-value-bind (status output) (cli "parse" good)
      (is (= 0 status))
      (is (search "function_definition [0, 0] - [2, 31]" output))
      (is (search "name: identifier [0, 4] - [0, 9]" output))
      (is (not (search "\"greet\"" output))))
    (is (search "name: identifier [0, 4] - [0, 9] \"greet\""
                (nth-value 1 (cli "parse" "--text" good))))
    (is (search "\"def\"" (nth-value 1 (cli "parse" "-a" good))))
    (multiple-value-bind (status output) (cli "parse" "--sexp" good)
      (is (= 0 status))
      (is (eql 0 (search "(module (function_definition name: (identifier)" output))))
    (multiple-value-bind (status output) (cli "parse" "--dot" good)
      (is (= 0 status))
      (is (eql 0 (search "digraph tree {" output))))
    ;; Syntax errors are reported, and counted in the status.
    (multiple-value-bind (status output errors) (cli "parse" "-s" bad)
      (is (= 1 status))
      (is (search "ERROR" output))
      (is (search ":1:1: syntax error" errors)))
    ;; The language can be said, and may be unknown.
    (is (= 0 (cli "parse" "-l" "python" good)))
    (is (= 0 (cli "parse" "--language=python" good)))
    (multiple-value-bind (status output errors) (cli "parse" "-l" "no-such-language" good)
      (declare (ignore output))
      (is (= 2 status))
      (is (search "no-such-language" errors)))))

(python-test cli-parse-json
  (with-source-files ((good "py" *cli-source*)
                      (bad "py" (format nil "x = (1 +~%")))
    (multiple-value-bind (documents status) (cli-json "parse" good)
      (is (= 0 status))
      (is (= 1 (length documents)))
      (let ((document (first documents)))
        (is (string= good (json-get document "file")))
        (is (string= "python" (json-get document "language")))
        (is (eq :false (json-get document "errors")))
        (is (string= "module" (json-get document "tree" "type")))
        (is (eq :true (json-get document "tree" "named")))
        (is (equalp #(0 0) (json-get document "tree" "start")))
        (is (= 0 (json-get document "tree" "start_byte")))
        (is (= (length *cli-source*) (json-get document "tree" "end_byte")))
        (let ((function (json-get document "tree" "children" 0)))
          (is (string= "function_definition" (json-get function "type")))
          (is (string= "name" (json-get function "children" 0 "field")))
          (is (equalp #(0 4) (json-get function "children" 0 "start")))
          (is (equalp #(0 9) (json-get function "children" 0 "end")))
          ;; Only named nodes, and no text, unless asked for.
          (is (null (json-get function "children" 0 "text")))
          (is (every (lambda (child) (eq :true (json-get child "named")))
                     (json-get function "children"))))))
    (let* ((document (first (cli-json "parse" "--text" "--all" good)))
           (function (json-get document "tree" "children" 0)))
      (is (string= "def" (json-get function "children" 0 "type")))
      (is (eq :false (json-get function "children" 0 "named")))
      (is (string= "def" (json-get function "children" 0 "text")))
      (is (string= "greet" (json-get function "children" 1 "text"))))
    (multiple-value-bind (documents status) (cli-json "parse" bad)
      (is (= 1 status))
      (is (eq :true (json-get (first documents) "errors"))))))

(python-test cli-several-files
  (with-source-files ((one "py" "x = 1")
                      (two "py" "y = 2")
                      (bad "py" "z = ("))
    ;; Each after its header.
    (multiple-value-bind (status output) (cli "parse" "-s" one two)
      (is (= 0 status))
      (is (string= (format nil "==> ~A <==~%(module (expression_statement (assignment left: (identifier) right: (integer))))~%==> ~A <==~%(module (expression_statement (assignment left: (identifier) right: (integer))))~%"
                           one two)
                   output)))
    ;; One file has no header.
    (is (not (search "==>" (nth-value 1 (cli "parse" "-s" one)))))
    ;; JSON is a line for each file, without headers.
    (multiple-value-bind (documents status) (cli-json "parse" one two)
      (is (= 0 status))
      (is (equal (list one two)
                 (mapcar (lambda (document) (json-get document "file")) documents))))
    ;; DOT is graphs and nothing else.
    (let ((output (nth-value 1 (cli "parse" "--dot" one two))))
      (is (not (search "==>" output)))
      (is (= 2 (count-if (lambda (line) (search "digraph" line))
                         (uiop:split-string output :separator '(#\Newline))))))
    ;; A file that cannot be read does not stop the others.
    (multiple-value-bind (status output errors)
        (cli "parse" "-s" one "/no/such/file.py" two)
      (is (= 2 status))
      (is (search "cannot read" errors))
      (is (search one output))
      (is (search two output))
      (is (= 2 (count-if (lambda (line) (search "(module" line))
                         (uiop:split-string output :separator '(#\Newline))))))
    ;; The worst status counts.
    (is (= 1 (cli "parse" "-s" one bad two)))
    (is (= 2 (cli "parse" "-s" bad "/no/such/file.py")))
    (is (= 2 (cli "parse" "-" "-")))))

(python-test cli-encoding
  (uiop:with-temporary-file (:pathname pathname :type "py")
    (with-open-file (out pathname :direction :output :if-exists :supersede
                                  :element-type '(unsigned-byte 8))
      (write-sequence (babel:string-to-octets "x = 'né'" :encoding :utf-16le) out))
    (let ((file (uiop:native-namestring pathname)))
      ;; As UTF-8 it is nonsense; as what it is, it is not.
      (is (= 1 (cli "parse" "-s" file)))
      (multiple-value-bind (status output) (cli "parse" "-s" "-e" "utf-16le" file)
        (is (= 0 status))
        (is (search "(assignment left: (identifier) right: (string" output)))
      (is (= 0 (cli "parse" "--encoding=UTF-16" file)))
      ;; Text comes out right, and offsets are bytes of the file.
      (let ((document (first (cli-json "query" "-q" "(string_content) @s"
                                       "-e" "utf-16le" file))))
        (is (string= "né" (json-get document "matches" 0 "captures" 0 "text")))
        (is (= 10 (json-get document "matches" 0 "captures" 0 "start_byte"))))
      (multiple-value-bind (status output errors) (cli "parse" "-e" "latin-1" file)
        (declare (ignore output))
        (is (= 2 status))
        (is (search "Unknown encoding" errors))))))

(python-test cli-query
  (with-source-files ((file "py" *cli-source*)
                      (query-file "scm" "(comment) @c"))
    (multiple-value-bind (status output) (cli "query" "-q" "(identifier) @id" file)
      (is (= 0 status))
      (is (search "@id [0, 4] - [0, 9] identifier \"greet\"" output)))
    (is (search "@c [1, 4] - [1, 8] comment \"# hi\""
                (nth-value 1 (cli "query" "-f" query-file file))))
    (let ((document (first (cli-json "query" "-q" "(identifier) @id" file))))
      (is (= 5 (length (json-get document "matches"))))
      (is (= 0 (json-get document "matches" 0 "pattern")))
      (is (string= "id" (json-get document "matches" 0 "captures" 0 "name")))
      (is (string= "identifier" (json-get document "matches" 0 "captures" 0 "type")))
      (is (string= "greet" (json-get document "matches" 0 "captures" 0 "text")))
      (is (equalp #(0 4) (json-get document "matches" 0 "captures" 0 "start"))))
    ;; A query there must be, and only one.
    (is (= 2 (cli "query" file)))
    (is (= 2 (cli "query" "-q" "(comment) @c" "-f" query-file file)))
    ;; A query that is wrong.
    (multiple-value-bind (status output errors) (cli "query" "-q" "(no_such_node) @x" file)
      (declare (ignore output))
      (is (= 2 status))
      (is (plusp (length errors))))))

(python-test cli-highlight
  (with-source-files ((file "py" "x = 1"))
    (let ((query "(identifier) @variable (integer) @number"))
      (multiple-value-bind (status output) (cli "highlight" "--html" "-q" query file)
        (is (= 0 status))
        (is (string= (format nil "<pre class=\"ts-highlight\"><span class=\"ts-variable\">x</span> = <span class=\"ts-number\">1</span></pre>~%")
                     output)))
      (let ((output (nth-value 1 (cli "highlight" "--html" "--standalone" "--theme" "dark"
                                      "-q" query file))))
        (is (eql 0 (search "<!DOCTYPE html>" output)))
        (is (search "#0d1117" output)))
      (is (search (format nil "~C[" (code-char 27))
                  (nth-value 1 (cli "highlight" "-q" query file))))
      (let ((document (first (cli-json "highlight" "-q" query file))))
        (is (= 2 (length (json-get document "spans"))))
        (is (string= "variable" (json-get document "spans" 0 "name")))
        (is (= 0 (json-get document "spans" 0 "start_byte")))
        (is (= 1 (json-get document "spans" 0 "end_byte")))
        (is (string= "python" (json-get document "spans" 0 "language")))
        (is (string= "number" (json-get document "spans" 1 "name"))))
      (is (= 2 (cli "highlight" "--theme" "puce" "-q" query file))))))

(python-test cli-tags-and-locals
  (with-source-files ((file "py" (format nil "def f(a):~%    b = a~%    return b + c~%")))
    (let ((tags "(function_definition name: (identifier) @name) @definition.function")
          (locals "(function_definition) @local.scope
                   (parameters (identifier) @local.definition)
                   (assignment left: (identifier) @local.definition)
                   (identifier) @local.reference"))
      (multiple-value-bind (status output) (cli "tags" "-q" tags file)
        (is (= 0 status))
        (is (search "function  def  [0, 4] - [0, 5]  def f(a):" output)))
      (let ((document (first (cli-json "tags" "-q" tags file))))
        (is (= 1 (length (json-get document "tags"))))
        (is (string= "f" (json-get document "tags" 0 "name")))
        (is (string= "function" (json-get document "tags" 0 "kind")))
        (is (eq :true (json-get document "tags" 0 "definition")))
        (is (string= "def f(a):" (json-get document "tags" 0 "line"))))
      (multiple-value-bind (status output) (cli "locals" "-q" locals file)
        (is (= 0 status))
        (is (search "def  a" output))
        (is (search "2 uses" output))
        (is (search "defined at [0, 6]" output))
        (is (search "not local" output)))
      (let ((document (first (cli-json "locals" "-q" locals file))))
        (is (= 2 (length (json-get document "definitions"))))
        (is (string= "a" (json-get document "definitions" 0 "name")))
        (is (= 2 (json-get document "definitions" 0 "references")))
        (is (eq :false (json-get document "definitions" 0 "hoisted")))
        (is (plusp (json-get document "scopes")))
        ;; The last name is not defined anywhere.
        (let ((last (json-get document "references"
                              (1- (length (json-get document "references"))))))
          (is (string= "c" (json-get last "name")))
          (is (eq :null (json-get last "definition"))))
        (is (find-if (lambda (reference)
                       (and (string= "b" (json-get reference "name"))
                            (equalp #(1 4) (json-get reference "definition"))))
                     (json-get document "references")))))))

(python-test cli-folds-and-indents
  (with-source-files ((file "py" (format nil "def f():~%    g(1,~%      2)~%    return 3~%")))
    (let ((folds "(function_definition) @fold")
          (indents "(function_definition) @indent.begin
                    ((argument_list) @indent.align
                      (#set! indent.open_delimiter \"(\")
                      (#set! indent.close_delimiter \")\"))"))
      (multiple-value-bind (status output) (cli "folds" "-q" folds file)
        (is (= 0 status))
        (is (string= (format nil "rows 0 to 3  function_definition~%") output)))
      (let ((document (first (cli-json "folds" "-q" folds file))))
        (is (= 0 (json-get document "folds" 0 "start_row")))
        (is (= 3 (json-get document "folds" 0 "end_row")))
        (is (string= "function_definition" (json-get document "folds" 0 "type"))))
      ;; Columns with a width, levels without.
      (multiple-value-bind (status output) (cli "indents" "-w" "4" "-q" indents file)
        (is (= 0 status))
        (is (equal '("0      def f():" "4          g(1," "6            2)"
                     "4          return 3" "4      ")
                   (butlast (uiop:split-string output :separator '(#\Newline))))))
      (is (search "col 6" (nth-value 1 (cli "indents" "-q" indents file))))
      (let ((document (first (cli-json "indents" "--width=2" "-q" indents file))))
        (is (= 2 (json-get document "width")))
        (is (equalp #(0 2 6 2 2) (json-get document "indents"))))
      (let ((document (first (cli-json "indents" "-q" indents file))))
        (is (eq :null (json-get document "width")))
        (is (= 1 (json-get document "indents" 1)))
        (is (= 6 (json-get document "indents" 2 "column"))))
      (is (= 2 (cli "indents" "-w" "wide" "-q" indents file)))
      (is (= 2 (cli "indents" "-w" "0" "-q" indents file))))))

(python-test cli-objects-and-injections
  (with-source-files ((file "py" *cli-source*))
    (let ((objects "(function_definition body: (block) @function.inner) @function.outer
                    (parameters (identifier) @parameter.inner)")
          (injections "((call function: (attribute attribute: (identifier) @_m)
                              arguments: (argument_list
                                . (string (string_content) @injection.content)))
                        (#eq? @_m \"match\")
                        (#set! injection.language \"regex\"))"))
      (multiple-value-bind (status output) (cli "objects" "-q" objects file)
        (is (= 0 status))
        (is (= 3 (count #\Newline output)))
        (is (search "parameter.inner  [0, 10] - [0, 14]  name" output)))
      (multiple-value-bind (status output)
          (cli "objects" "-n" "function.inner" "-q" objects file)
        (is (= 0 status))
        (is (= 1 (count #\Newline output)))
        (is (search "function.inner" output)))
      (let ((document (first (cli-json "objects" "--name" "parameter.inner"
                                       "-q" objects file))))
        (is (= 1 (length (json-get document "objects"))))
        (is (string= "parameter.inner" (json-get document "objects" 0 "name")))
        (is (string= "name" (json-get document "objects" 0 "text")))
        (is (= 10 (json-get document "objects" 0 "start_byte")))
        (is (equalp #(0 14) (json-get document "objects" 0 "end"))))
      (multiple-value-bind (status output) (cli "injections" "-q" injections file)
        (is (= 0 status))
        (is (string= (format nil "regex  [2, 21] - [2, 23]  a+~%") output)))
      (let ((document (first (cli-json "injections" "-q" injections file))))
        (is (= 1 (length (json-get document "injections"))))
        (is (string= "regex" (json-get document "injections" 0 "language")))
        (is (eq :false (json-get document "injections" 0 "combined")))
        (is (string= "a+" (json-get document "injections" 0 "text")))
        (is (equalp #(2 21) (json-get document "injections" 0 "ranges" 0 "start")))))))

(python-test cli-query-files
  ;; Without a query on the command line, the query file of the language.
  (with-source-files ((file "py" (format nil "def f():~%    return 1~%")))
    (uiop:with-temporary-file (:pathname marker)
      (let* ((directory (uiop:ensure-directory-pathname
                         (format nil "~A-queries" (uiop:native-namestring marker))))
             (folds (merge-pathnames "python/folds.scm" directory)))
        (ensure-directories-exist folds)
        (unwind-protect
             (progn
               (with-open-file (out folds :direction :output :if-exists :supersede)
                 (write-string "(function_definition) @fold" out))
               (let ((ts:*query-directories* ts:*query-directories*))
                 (multiple-value-bind (status output)
                     (cli "folds" "-Q" (uiop:native-namestring directory) file)
                   (is (= 0 status))
                   (is (search "rows 0 to 1  function_definition" output))))
               ;; And a kind of query that is nowhere.
               (let ((ts:*query-directories* ts:*query-directories*))
                 (multiple-value-bind (status output errors)
                     (cli "objects" "-Q" (uiop:native-namestring directory) file)
                   (declare (ignore output))
                   (is (= 2 status))
                   (is (search "textobjects.scm" errors)))))
          (uiop:delete-directory-tree directory :validate t))))))

(python-test cli-languages
  (multiple-value-bind (status output) (cli "languages")
    (is (= 0 status))
    (is (search "python" output)))
  (let ((document (first (cli-json "languages"))))
    (let ((python (find "python" (json-get document "languages")
                        :key (lambda (language) (json-get language "name"))
                        :test #'string=)))
      (is (not (null python)))
      (is (integerp (json-get python "abi"))))))
