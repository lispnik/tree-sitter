;;;; directives.lisp -- what a query says is to be done with what it captured
;;;;
;;;; A directive is a predicate whose name ends in an exclamation mark.  It
;;;; does not choose among matches; it changes what a capture stands for.
;;;; The ones here are those of Neovim, which the queries written for it
;;;; use:
;;;;
;;;;   (#offset! @capture start-row start-column end-row end-column)
;;;;       moves the ends of what the capture covers
;;;;   (#trim! @capture)
;;;;       leaves the blank lines at the end out of it; with four more
;;;;       arguments, each 1 or 0, leaves out blank lines at the start,
;;;;       spaces at the start, blank lines at the end and spaces at the end
;;;;   (#gsub! @capture "pattern" "replacement")
;;;;       replaces what matches the Lua pattern in the text of the capture
;;;;   (#downcase! @capture)
;;;;       lowers the text of the capture
;;;;
;;;; The first two count for folds, text objects and the content of
;;;; injections; the last two for the name of an injected language.

(in-package #:tree-sitter)

(defun source-lines (tree)
  "A vector with, for each line of the text of TREE, the byte offsets of its
first character that is not a space or tab and of its end, as a cons.  For a
blank line the two are the same.  A second vector has the start of each line."
  (let* ((source (or (tree-source tree) (error 'missing-source :tree tree)))
         (encoding (tree-encoding tree))
         (width (if (member encoding '(:utf-16le :utf-16be)) 2 1))
         (low (if (eq encoding :utf-16be) 1 0))
         (high (if (eq encoding :utf-16be) 0 1))
         (lines (make-array 16 :adjustable t :fill-pointer 0))
         (starts (make-array 16 :adjustable t :fill-pointer 0))
         (length (length source)))
    (flet ((unit (i)
             (if (= width 1)
                 (aref source i)
                 (if (< (1+ i) length)
                     (+ (aref source (+ i low)) (ash (aref source (+ i high)) 8))
                     0))))
      (loop with start = 0
            do (let* ((end (loop for i from start below length by width
                                 when (= 10 (unit i)) return i
                                 finally (return length)))
                      (text-end (if (and (> end start) (= 13 (unit (- end width))))
                                    (- end width)
                                    end))
                      (first (loop for i from start below text-end by width
                                   unless (member (unit i) '(32 9)) return i
                                   finally (return text-end))))
                 (vector-push-extend (cons first text-end) lines)
                 (vector-push-extend start starts)
                 (when (>= end length) (return))
                 (setf start (+ end width)))))
    (values lines starts)))

(defstruct (document (:constructor make-document (tree)))
  "The text of TREE as lines, worked out when it is first asked for."
  tree (lines nil) (starts nil))

(defun document-line-starts (document)
  "A vector of the byte offset at which each line of DOCUMENT starts."
  (or (document-starts document)
      (multiple-value-bind (lines starts) (source-lines (document-tree document))
        (setf (document-lines document) lines
              (document-starts document) starts))))

(defun document-point (document byte)
  "The POINT of BYTE in DOCUMENT."
  (let* ((starts (document-line-starts document))
         (low 0)
         (high (1- (length starts))))
    (loop while (< low high)
          do (let ((middle (ceiling (+ low high) 2)))
               (if (<= (aref starts middle) byte)
                   (setf low middle)
                   (setf high (1- middle)))))
    (make-point low (- byte (aref starts low)))))

(defun node-extent (node)
  "A list of the start byte, end byte, start point and end point of NODE."
  (list (node-start-byte node) (node-end-byte node)
        (node-start-point node) (node-end-point node)))

(defun extents-union (extents)
  "The extent that reaches from the first of EXTENTS to the last."
  (let ((first (reduce (lambda (a b) (if (<= (first a) (first b)) a b)) extents))
        (last (reduce (lambda (a b) (if (>= (second a) (second b)) a b)) extents)))
    (list (first first) (second last) (third first) (fourth last))))

(defun offset-extent (extent offsets document)
  "EXTENT with its ends moved by OFFSETS, a list of rows and columns to add
to the start and to the end.  A move to another row needs the text."
  (destructuring-bind (start-byte end-byte start-point end-point) extent
    (destructuring-bind (&optional (start-row 0) (start-column 0)
                           (end-row 0) (end-column 0) &rest more)
        offsets
      (declare (ignore more))
      (flet ((moved (byte point rows columns)
               (if (zerop rows)
                   (values (max 0 (+ byte columns))
                           (make-point (point-row point)
                                       (max 0 (+ (point-column point) columns))))
                   (let* ((starts (document-line-starts document))
                          (row (max 0 (min (+ (point-row point) rows)
                                           (1- (length starts)))))
                          (column (max 0 (+ (point-column point) columns))))
                     (values (+ (aref starts row) column)
                             (make-point row column))))))
        (multiple-value-bind (new-start new-start-point)
            (moved start-byte start-point start-row start-column)
          (multiple-value-bind (new-end new-end-point)
              (moved end-byte end-point end-row end-column)
            (if (< new-end new-start)
                ;; Not a stretch of text any more: leave it as it was.
                extent
                (list new-start new-end new-start-point new-end-point))))))))

(defun trim-extent (extent flags document)
  "EXTENT without the blank text at its ends that FLAGS, a list of four
booleans, say to leave out: blank lines at the start, spaces at the start of
the first line, blank lines at the end and spaces at the end of the last
line.  Text that is blank altogether is left as it is."
  (destructuring-bind (start end start-point end-point) extent
    (destructuring-bind (start-lines start-columns end-lines end-columns) flags
      (let* ((tree (document-tree document))
             (source (tree-source tree)))
        (if (null source)
            extent
            (let* ((encoding (tree-encoding tree))
                   (width (if (member encoding '(:utf-16le :utf-16be)) 2 1))
                   (low (if (eq encoding :utf-16be) 1 0))
                   (high (if (eq encoding :utf-16be) 0 1))
                   (limit (length source))
                   (new-start (min start limit))
                   (new-end (min end limit)))
              (labels ((unit (i)
                         (cond ((= width 1) (aref source i))
                               ((< (1+ i) limit)
                                (+ (aref source (+ i low))
                                   (ash (aref source (+ i high)) 8)))
                               (t 0)))
                       (space-p (i) (member (unit i) '(32 9 13 11 12)))
                       (blank-p (from to)
                         (loop for i from from below to by width
                               always (space-p i)))
                       (last-line-start ()
                         ;; Where the last line of what is left starts.
                         (loop for i from (- new-end width) downto new-start by width
                               when (= 10 (unit i)) return (+ i width)
                               finally (return new-start)))
                       (first-line-end ()
                         ;; The newline that ends the first line, if any.
                         (loop for i from new-start below new-end by width
                               when (= 10 (unit i)) return i)))
                (when (loop for i from new-start below new-end by width
                            always (or (space-p i) (= 10 (unit i))))
                  (return-from trim-extent extent))
                (when end-lines
                  (loop for line-start = (last-line-start)
                        while (and (> line-start new-start)
                                   (blank-p line-start new-end))
                        do (setf new-end (- line-start width))))
                (when end-columns
                  (loop while (and (> new-end new-start) (space-p (- new-end width)))
                        do (decf new-end width)))
                (when start-lines
                  (loop for line-end = (first-line-end)
                        while (and line-end (blank-p new-start line-end))
                        do (setf new-start (+ line-end width))))
                (when start-columns
                  (loop while (and (< new-start new-end) (space-p new-start))
                        do (incf new-start width)))
                (if (and (= new-start start) (= new-end end))
                    extent
                    (list new-start new-end
                          (if (= new-start start)
                              start-point
                              (document-point document new-start))
                          (if (= new-end end)
                              end-point
                              (document-point document new-end)))))))))))

(defun directive-for-p (predicate directive name)
  "True if PREDICATE is DIRECTIVE applied to the capture NAME."
  (and (string= directive (first predicate))
       (equal (list :capture name) (second predicate))))

(defun adjusted-extent (query match name node document)
  "The extent of NODE, which MATCH captured under NAME, as the #offset! and
#trim! directives of the pattern leave it.  A second value is true if they
changed it."
  (let* ((original (node-extent node))
         (extent original))
    (dolist (predicate (query-predicates query (match-pattern-index match)))
      (cond ((directive-for-p predicate "offset!" name)
             (setf extent
                   (offset-extent extent
                                  (mapcar (lambda (argument)
                                            (or (and (stringp argument)
                                                     (ignore-errors
                                                      (parse-integer argument)))
                                                0))
                                          (cddr predicate))
                                  document)))
            ((directive-for-p predicate "trim!" name)
             (let ((flags (mapcar (lambda (argument) (equal argument "1"))
                                  (cddr predicate))))
               (setf extent
                     (trim-extent extent
                                  (list (first flags)
                                        (second flags)
                                        ;; On its own it is the blank lines
                                        ;; at the end that go.
                                        (or (third flags) (null (cddr predicate)))
                                        (fourth flags))
                                  document))))))
    (values extent (not (eq extent original)))))

(defun lua-replacement (replacement)
  "The Lua REPLACEMENT string as one for CL-PPCRE."
  (with-output-to-string (out)
    (loop with length = (length replacement)
          with i = 0
          while (< i length)
          do (let ((char (char replacement i)))
               (incf i)
               (cond ((and (char= char #\%) (< i length))
                      (let ((next (char replacement i)))
                        (incf i)
                        (cond ((char= next #\0) (write-string "\\&" out))
                              ((digit-char-p next) (format out "\\~C" next))
                              ((char= next #\\) (write-string "\\\\" out))
                              (t (write-char next out)))))
                     ((char= char #\\) (write-string "\\\\" out))
                     (t (write-char char out)))))))

(defun lua-gsub (text pattern replacement)
  "TEXT with every match of the Lua PATTERN replaced by REPLACEMENT, in
which %1 to %9 stand for what the pattern captured and %0 for the whole
match.  TEXT as it is if the pattern is one this library cannot read."
  (let ((regex (ignore-errors (lua-pattern-regex pattern))))
    (if regex
        (or (ignore-errors
             (values (cl-ppcre:regex-replace-all (scanner regex) text
                                                 (lua-replacement replacement))))
            text)
        text)))

(defun directed-text (query match name text)
  "TEXT, the text of what MATCH captured under NAME, as the #gsub! and
#downcase! directives of the pattern leave it."
  (dolist (predicate (query-predicates query (match-pattern-index match)) text)
    (cond ((and (directive-for-p predicate "gsub!" name)
                (stringp (third predicate))
                (stringp (fourth predicate)))
           (setf text (lua-gsub text (third predicate) (fourth predicate))))
          ((directive-for-p predicate "downcase!" name)
           (setf text (string-downcase text))))))
