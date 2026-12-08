;;;; offsets.lisp -- between characters and bytes
;;;;
;;;; tree-sitter counts in bytes of the encoded text; Lisp strings, and most
;;;; editors, count in characters.  These functions convert.  Each one reads
;;;; the text up to the position in question, so a program that converts many
;;;; positions in a large text should go through it once in order instead.

(in-package #:tree-sitter)

(defun character-byte-offset (string index &key (encoding :utf-8))
  "The byte offset in the ENCODING of STRING at which its character INDEX
begins.  INDEX may be the length of STRING, for the end."
  (values (babel:string-size-in-octets string :end index :encoding encoding)))

(defun byte-character-offset (source byte-offset &key (encoding :utf-8))
  "The index of the character that begins at BYTE-OFFSET in SOURCE, a string
or a vector of octets in ENCODING.  This is the inverse of
CHARACTER-BYTE-OFFSET.  BYTE-OFFSET must be on a character boundary."
  (let ((octets (ensure-octets source encoding)))
    (values (babel:vector-size-in-chars octets
                                        :end (min byte-offset (length octets))
                                        :encoding encoding))))

(defun character-point (string index &key (encoding :utf-8))
  "The POINT (row and byte column) of the character INDEX of STRING, as
tree-sitter counts it for text in ENCODING."
  (let* ((line-start (let ((newline (position #\Newline string
                                              :end index :from-end t)))
                       (if newline (1+ newline) 0)))
         (row (count #\Newline string :end index)))
    (make-point row (babel:string-size-in-octets string :start line-start
                                                        :end index
                                                        :encoding encoding))))

(defun make-string-edit (old-string new-string start old-end new-end
                         &key (encoding :utf-8))
  "The INPUT-EDIT for a change described in characters: the characters from
START to OLD-END of OLD-STRING were replaced, and the replacement runs from
START to NEW-END in NEW-STRING.  The result is what TREE-EDIT wants for text
in ENCODING."
  (make-input-edit
   :start-byte (character-byte-offset old-string start :encoding encoding)
   :old-end-byte (character-byte-offset old-string old-end :encoding encoding)
   :new-end-byte (character-byte-offset new-string new-end :encoding encoding)
   :start-point (character-point old-string start :encoding encoding)
   :old-end-point (character-point old-string old-end :encoding encoding)
   :new-end-point (character-point new-string new-end :encoding encoding)))

(defun node-character-range (node)
  "The indexes of the first character of NODE and of the character after its
last, in the text the tree was parsed from as a string.  The tree must have
its source attached."
  (let* ((tree (node-tree node))
         (source (or (tree-source tree) (error 'missing-source :tree tree)))
         (encoding (tree-encoding tree))
         (start (babel:vector-size-in-chars source :end (node-start-byte node)
                                                   :encoding encoding)))
    (values start
            (+ start (babel:vector-size-in-chars source
                                                 :start (node-start-byte node)
                                                 :end (node-end-byte node)
                                                 :encoding encoding)))))
