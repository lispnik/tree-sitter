;;;; cli/main.lisp -- command line driver for the tree-sitter bindings
;;;;
;;;; Build the executable with (asdf:make "tree-sitter/cli").

(defpackage #:tree-sitter/cli
  (:use #:cl)
  (:local-nicknames (#:ts #:tree-sitter))
  (:export #:main #:run))

(in-package #:tree-sitter/cli)

(defparameter *program* "cl-tree-sitter")

(defparameter *usage* "Usage: ~A <command> [options] FILE...

Commands:
  parse FILE...        Print the syntax tree of each FILE
  query FILE...        Run a query and print what it captures
  highlight FILE...    Print each FILE with syntax highlighting
  tags FILE...         List the names each FILE defines and uses
  locals FILE...       List local definitions and what refers to them
  folds FILE...        List the stretches of lines that can be folded
  indents FILE...      Print each line with the indentation it should have
  objects FILE...      List text objects: functions, parameters and the like
  injections FILE...   List the text that is in another language
  languages            List the grammars that can be loaded
  help                 Show this message

FILE may be - to read standard input (then --language is required).  With
several files, each one's output follows a line ==> FILE <==.

Options for every command that takes files:
  -l, --language NAME  Grammar to use (default: from the file extension)
  -L, --libdir DIR     Also look for grammar libraries in DIR
  -e, --encoding NAME  utf-8 (the default), utf-16le or utf-16be
      --json           Write one JSON object per file, each on a line

Options for parse:
  -a, --all            Include anonymous nodes such as punctuation
  -t, --text           Show the source text of leaf nodes
  -s, --sexp           Print a compact S-expression instead of a tree
      --dot            Print the tree as a graph in the DOT language

Queries.  The query command needs one of these; the commands after it read
highlights.scm, tags.scm, locals.scm, folds.scm, indents.scm,
textobjects.scm or injections.scm for the language unless one is given:
  -q, --query PATTERN  The query, as a string
  -f, --query-file PATH  Read the query from a file
  -Q, --queries DIR    Also look for query files in DIR/LANGUAGE/

Options for highlight:
      --html           Write HTML instead of colouring for a terminal
      --standalone     With --html, write a whole page with its stylesheet
      --theme NAME     256 for a terminal with 256 colours; with
                       --standalone, light (the default) or dark

Options for indents:
  -w, --width N        Columns in one level; without it levels are printed

Options for objects:
  -n, --name NAME      Only the objects of this name, such as function.outer

Grammars are shared libraries named libtree-sitter-NAME, searched for in the
directories of TREE_SITTER_LIBDIR and in the usual library directories.
Query files are searched for in the directories of TREE_SITTER_QUERY_DIR and
in share/tree-sitter/queries next to the library directories.

Rows, columns and byte offsets are counted from zero.

Exit status: 0 on success, 1 if parse found syntax errors, 2 on failure.
")

(define-condition usage-error (error)
  ((message :initarg :message :reader usage-error-message))
  (:report (lambda (c stream) (write-string (usage-error-message c) stream))))

(defun usage-error (control &rest arguments)
  (error 'usage-error :message (apply #'format nil control arguments)))

;;; ---------------------------------------------------------------------------
;;; Options

(defparameter *options*
  ;; (long short key takes-argument)
  '(("--language" "-l" :language t)
    ("--libdir" "-L" :libdir t)
    ("--all" "-a" :all nil)
    ("--text" "-t" :text nil)
    ("--sexp" "-s" :sexp nil)
    ("--query" "-q" :query t)
    ("--query-file" "-f" :query-file t)
    ("--queries" "-Q" :queries t)
    ("--html" nil :html nil)
    ("--standalone" nil :standalone nil)
    ("--theme" nil :theme t)
    ("--encoding" "-e" :encoding t)
    ("--json" nil :json nil)
    ("--dot" nil :dot nil)
    ("--width" "-w" :width t)
    ("--name" "-n" :name t)
    ("--help" "-h" :help nil)))

(defun parse-arguments (arguments)
  "Split ARGUMENTS into a plist of options and a list of positional
arguments.  Accepts -x VALUE, --long VALUE and --long=VALUE."
  (let ((options '()) (positional '()))
    (loop while arguments
          do (let* ((argument (pop arguments))
                    (equals (and (> (length argument) 2)
                                 (string= "--" argument :end2 2)
                                 (position #\= argument)))
                    (name (if equals (subseq argument 0 equals) argument))
                    (spec (find-if (lambda (spec)
                                     (or (string= name (first spec))
                                         (equal name (second spec))))
                                   *options*)))
               (cond ((string= argument "--")
                      (setf positional (append (reverse arguments) positional)
                            arguments nil))
                     ((or (string= argument "-")
                          (zerop (length argument))
                          (char/= #\- (char argument 0)))
                      (push argument positional))
                     ((null spec)
                      (usage-error "Unknown option: ~A" name))
                     ((not (fourth spec))
                      (when equals
                        (usage-error "Option ~A does not take a value." name))
                      (setf (getf options (third spec)) t))
                     (equals
                      (setf (getf options (third spec)) (subseq argument (1+ equals))))
                     ((null arguments)
                      (usage-error "Option ~A needs a value." name))
                     (t
                      (setf (getf options (third spec)) (pop arguments))))))
    (values options (nreverse positional))))

;;; ---------------------------------------------------------------------------
;;; Input

(defparameter *extensions*
  '(("py" . "python") ("pyi" . "python") ("rb" . "ruby") ("js" . "javascript")
    ("mjs" . "javascript") ("cjs" . "javascript") ("jsx" . "javascript")
    ("ts" . "typescript") ("tsx" . "tsx") ("c" . "c") ("h" . "c")
    ("cc" . "cpp") ("cpp" . "cpp") ("cxx" . "cpp") ("hpp" . "cpp")
    ("cs" . "c-sharp") ("rs" . "rust") ("go" . "go") ("java" . "java")
    ("kt" . "kotlin") ("swift" . "swift") ("json" . "json") ("sh" . "bash")
    ("bash" . "bash") ("html" . "html") ("css" . "css") ("lua" . "lua")
    ("hs" . "haskell") ("ml" . "ocaml") ("php" . "php") ("scala" . "scala")
    ("toml" . "toml") ("yaml" . "yaml") ("yml" . "yaml") ("md" . "markdown")
    ("lisp" . "commonlisp") ("cl" . "commonlisp") ("asd" . "commonlisp")
    ("el" . "elisp") ("ex" . "elixir") ("exs" . "elixir") ("zig" . "zig"))
  "File extensions and the grammars that go with them.")

(defun language-for-file (file)
  "The grammar name for FILE: from the table of well known extensions, or
else the extension itself, so that x.foo is parsed with libtree-sitter-foo."
  (let ((type (and (string/= file "-") (pathname-type file))))
    (cond ((null type)
           (usage-error "Cannot tell the language of ~A; use --language." file))
          ((cdr (assoc type *extensions* :test #'string-equal)))
          (t (string-downcase type)))))

(defun read-file-octets (file)
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun read-stream-octets (stream)
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (chunks '()))
    (loop for count = (read-sequence buffer stream)
          do (push (subseq buffer 0 count) chunks)
          until (< count (length buffer)))
    (apply #'concatenate '(vector (unsigned-byte 8)) (nreverse chunks))))

(defun read-octets (file)
  "The contents of FILE, or of standard input if FILE is -."
  (if (string= file "-")
      ;; SBCL's standard input stream accepts both characters and bytes.
      (read-stream-octets #+sbcl sb-sys:*stdin* #-sbcl *standard-input*)
      (read-file-octets file)))

(defun option-encoding (options)
  (let ((name (getf options :encoding)))
    (cond ((null name) :utf-8)
          ((member name '("utf-8" "utf8") :test #'string-equal) :utf-8)
          ((member name '("utf-16le" "utf16le" "utf-16" "utf16") :test #'string-equal)
           :utf-16le)
          ((member name '("utf-16be" "utf16be") :test #'string-equal) :utf-16be)
          (t (usage-error "Unknown encoding ~S: use utf-8, utf-16le or utf-16be."
                          name)))))

(defun parse-file (options file)
  "Parse FILE as the options say.  Returns the tree."
  (ts:parse-octets (ts:load-language (or (getf options :language)
                                         (language-for-file file)))
                   (read-octets file)
                   :encoding (option-encoding options)))

(defun for-each-file (options positional function &key (headers t))
  "Call FUNCTION with the name and the syntax tree of each file named on the
command line and return the largest of the statuses it returns.  A file that
cannot be dealt with is reported and counts as status 2; the others are
still done."
  (when (null positional)
    (usage-error "Expected a FILE argument."))
  (when (> (count "-" positional :test #'string=) 1)
    (usage-error "Standard input can be read only once."))
  (when (getf options :libdir)
    (push (getf options :libdir) ts:*library-directories*))
  (when (getf options :queries)
    (push (getf options :queries) ts:*query-directories*))
  (option-encoding options)
  (let ((status 0)
        (several (rest positional)))
    (dolist (file positional status)
      (when (and several headers (not (getf options :json)))
        (format t "==> ~A <==~%" file))
      (setf status
            (max status
                 (handler-case (or (funcall function file (parse-file options file))
                                   0)
                   (ts:tree-sitter-error (e)
                     (finish-output)
                     (format *error-output* "~A: ~A: ~A~%" *program* file e)
                     2)
                   (file-error (e)
                     (finish-output)
                     (format *error-output* "~A: cannot read ~A~%" *program*
                             (uiop:native-namestring (file-error-pathname e)))
                     2)))))))

(defvar *queries* (make-hash-table :test 'equal)
  "The queries made so far, so that each is made once for many files.")

(defun file-query (options language kind)
  "The query to run for LANGUAGE: the one given on the command line, or the
query file of KIND for the language."
  (let ((key (cons (ts:language-name language) kind)))
    (or (gethash key *queries*)
        (setf (gethash key *queries*)
              (cond ((and (getf options :query) (getf options :query-file))
                     (usage-error "Give either --query or --query-file, not both."))
                    ((getf options :query)
                     (ts:make-query language (getf options :query)))
                    ((getf options :query-file)
                     (ts:make-query language
                                    (uiop:read-file-string (getf options :query-file)
                                                           :external-format :utf-8)))
                    (kind (ts:load-query language kind))
                    (t (usage-error
                        "A query is required: use --query or --query-file.")))))))

;;; ---------------------------------------------------------------------------
;;; JSON
;;;
;;; A JSON value is :TRUE, :FALSE, :NULL, a number, a string, a list or
;;; vector of values for an array, or what OBJECT returns.

(defun object (&rest keys-and-values)
  "A JSON object of KEYS-AND-VALUES; a key whose value is :OMIT is left out."
  (cons :object
        (loop for (key value) on keys-and-values by #'cddr
              unless (eq value :omit)
                collect (cons key value))))

(defun write-json-string (string stream)
  (write-char #\" stream)
  (loop for char across string
        for code = (char-code char)
        do (cond ((char= char #\") (write-string "\\\"" stream))
                 ((char= char #\\) (write-string "\\\\" stream))
                 ((char= char #\Newline) (write-string "\\n" stream))
                 ((char= char #\Tab) (write-string "\\t" stream))
                 ((char= char #\Return) (write-string "\\r" stream))
                 ((<= 32 code 126) (write-char char stream))
                 ((< code #x10000) (format stream "\\u~(~4,'0X~)" code))
                 (t
                  ;; Beyond the basic plane: a pair of surrogates.
                  (let ((offset (- code #x10000)))
                    (format stream "\\u~(~4,'0X~)\\u~(~4,'0X~)"
                            (+ #xD800 (ash offset -10))
                            (+ #xDC00 (logand offset #x3FF)))))))
  (write-char #\" stream))

(defun write-json (value &optional (stream *standard-output*))
  (cond ((eq value :true) (write-string "true" stream))
        ((eq value :false) (write-string "false" stream))
        ((eq value :null) (write-string "null" stream))
        ((integerp value) (format stream "~D" value))
        ((realp value) (format stream "~F" value))
        ((stringp value) (write-json-string value stream))
        ((and (consp value) (eq :object (car value)))
         (write-char #\{ stream)
         (loop for ((key . member) . more) on (cdr value)
               do (write-json-string key stream)
                  (write-char #\: stream)
                  (write-json member stream)
                  (when more (write-char #\, stream)))
         (write-char #\} stream))
        ((typep value 'sequence)
         (write-char #\[ stream)
         (let ((first t))
           (map nil (lambda (element)
                      (unless first (write-char #\, stream))
                      (setf first nil)
                      (write-json element stream))
                value))
         (write-char #\] stream))
        (t (error "~S is not a JSON value." value))))

(defun write-json-line (value)
  (write-json value)
  (terpri))

(defun json-boolean (value) (if value :true :false))

(defun json-point (point)
  (list (ts:point-row point) (ts:point-column point)))

(defun json-node-position (node)
  "The keys and values that say where NODE is, for OBJECT."
  (list "start" (json-point (ts:node-start-point node))
        "end" (json-point (ts:node-end-point node))
        "start_byte" (ts:node-start-byte node)
        "end_byte" (ts:node-end-byte node)))

;;; ---------------------------------------------------------------------------
;;; Output

(defun format-point (point)
  (format nil "[~D, ~D]" (ts:point-row point) (ts:point-column point)))

(defun one-line (text &optional (limit 60))
  "TEXT with newlines made visible and cut down to LIMIT characters."
  (let ((text (with-output-to-string (out)
                (loop for char across text
                      do (case char
                           (#\Newline (write-string "\\n" out))
                           (#\Tab (write-string "\\t" out))
                           (t (write-char char out)))))))
    (if (> (length text) limit)
        (concatenate 'string (subseq text 0 limit) "...")
        text)))

(defun print-tree (root stream &key all text)
  "Print the tree under ROOT, one node per line, indented by depth."
  (let ((cursor (ts:make-cursor root)))
    (labels ((visit (depth)
               (let ((node (ts:cursor-node cursor)))
                 (when (or all (ts:node-named-p node))
                   (format stream "~V@T~@[~A: ~]~:[~S~;~A~] ~A - ~A~@[ ~A~]~@[ ~S~]~%"
                           (* 2 depth)
                           (ts:cursor-field-name cursor)
                           (ts:node-named-p node)
                           (ts:node-type node)
                           (format-point (ts:node-start-point node))
                           (format-point (ts:node-end-point node))
                           (and (ts:node-missing-p node) "MISSING")
                           (and text
                                (ts:node-named-p node)
                                (zerop (ts:node-named-child-count node))
                                (one-line (ts:node-text node))))
                   (incf depth))
                 (when (ts:cursor-goto-first-child cursor)
                   (loop do (visit depth)
                         while (ts:cursor-goto-next-sibling cursor))
                   (ts:cursor-goto-parent cursor)))))
      (visit 0))))

(defun report-errors (root file)
  "Describe the syntax errors under ROOT on standard error.  Returns the
number of errors."
  (let ((count 0))
    (ts:do-tree (node root)
      (when (or (ts:node-error-p node) (ts:node-missing-p node))
        (incf count)
        (let ((point (ts:node-start-point node)))
          (format *error-output* "~A:~D:~D: ~:[syntax error~;missing ~:*~A~]~%"
                  file (1+ (ts:point-row point)) (1+ (ts:point-column point))
                  (and (ts:node-missing-p node) (ts:node-type node))))))
    count))

;;; ---------------------------------------------------------------------------
;;; Commands

(defun json-tree (root all text)
  "The tree under ROOT as a JSON value."
  (let ((cursor (ts:make-cursor root)))
    (labels ((visit ()
               (let* ((node (ts:cursor-node cursor))
                      (field (ts:cursor-field-name cursor))
                      (children '()))
                 (when (ts:cursor-goto-first-child cursor)
                   (loop do (when (or all (ts:node-named-p (ts:cursor-node cursor)))
                              (push (visit) children))
                         while (ts:cursor-goto-next-sibling cursor))
                   (ts:cursor-goto-parent cursor))
                 (apply #'object
                        "type" (ts:node-type node)
                        "named" (json-boolean (ts:node-named-p node))
                        "field" (or field :omit)
                        "missing" (if (ts:node-missing-p node) :true :omit)
                        "error" (if (ts:node-error-p node) :true :omit)
                        (append (json-node-position node)
                                (list "text" (if (and text
                                                      (zerop (ts:node-child-count node)))
                                                 (ts:node-text node)
                                                 :omit)
                                      "children" (if children
                                                     (nreverse children)
                                                     :omit)))))))
      (visit))))

(defun command-parse (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let ((root (ts:tree-root-node tree)))
       (cond ((getf options :json)
              (write-json-line
               (object "file" file
                       "language" (ts:language-name (ts:tree-language tree))
                       "errors" (json-boolean (ts:node-has-error-p root))
                       "tree" (json-tree root (getf options :all)
                                         (getf options :text)))))
             ((getf options :dot)
              (write-string (ts:tree-dot-graph tree)))
             ((getf options :sexp)
              (format t "~A~%" (ts:node-string root)))
             (t
              (print-tree root *standard-output*
                          :all (getf options :all) :text (getf options :text))))
       (if (ts:node-has-error-p root)
           (progn (finish-output)
                  (report-errors root file)
                  1)
           0)))
   ;; A header would not be DOT.
   :headers (not (getf options :dot))))

(defun command-query (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let ((root (ts:tree-root-node tree))
           (query (file-query options (ts:tree-language tree) nil))
           (matches '()))
       (ts:do-query-matches (match query root)
         (if (getf options :json)
             (push (object "pattern" (ts:match-pattern-index match)
                           "captures"
                           (mapcar (lambda (capture)
                                     (let ((node (ts:capture-node capture)))
                                       (apply #'object
                                              "name" (ts:capture-name capture)
                                              "type" (ts:node-type node)
                                              (append (json-node-position node)
                                                      (list "text"
                                                            (ts:node-text node))))))
                                   (ts:match-captures match)))
                   matches)
             (progn
               (format t "pattern ~D~%" (ts:match-pattern-index match))
               (dolist (capture (ts:match-captures match))
                 (let ((node (ts:capture-node capture)))
                   (format t "  @~A ~A - ~A ~A ~S~%"
                           (ts:capture-name capture)
                           (format-point (ts:node-start-point node))
                           (format-point (ts:node-end-point node))
                           (ts:node-type node)
                           (one-line (ts:node-text node))))))))
       (when (getf options :json)
         (write-json-line (object "file" file "matches" (nreverse matches))))
       0))))

(defun file-highlighter (options language)
  (if (or (getf options :query) (getf options :query-file))
      (let ((key (cons (ts:language-name language) :highlighter)))
        (or (gethash key *queries*)
            (setf (gethash key *queries*)
                  (ts:make-highlighter
                   language :highlights (file-query options language "highlights")))))
      (or (ts:find-highlighter (ts:language-name language))
          ;; Report where the query file was looked for.
          (ts:load-highlighter language))))

(defun command-highlight (options positional)
  (let ((theme (getf options :theme)))
    (unless (member theme '(nil "256" "light" "dark") :test #'equal)
      (usage-error "Unknown theme ~S: use 256, light or dark." theme))
    (for-each-file
     options positional
     (lambda (file tree)
       (let ((highlighter (file-highlighter options (ts:tree-language tree))))
         (cond ((getf options :json)
                (write-json-line
                 (object "file" file
                         "spans"
                         (mapcar (lambda (span)
                                   (object "start_byte" (ts:span-start-byte span)
                                           "end_byte" (ts:span-end-byte span)
                                           "name" (ts:span-name span)
                                           "language" (ts:span-language span)))
                                 (ts:highlight-tree highlighter tree)))))
               ((and (getf options :html) (getf options :standalone))
                (let ((dark (equal theme "dark")))
                  (format t "<!DOCTYPE html>~%<html><head><meta charset=\"utf-8\">~%<style>~%")
                  (format t "pre.ts-highlight { background: ~:[#ffffff~;#0d1117~]; ~
                             color: ~:[#24292f~;#e6edf3~]; padding: 1em; }~%"
                          dark dark)
                  (ts:write-highlight-stylesheet
                   :theme (if dark ts:*html-theme-dark* ts:*html-theme*))
                  (format t "</style></head>~%<body><pre class=\"ts-highlight\">")
                  (ts:write-highlighted-html highlighter tree)
                  (format t "</pre></body></html>~%")))
               ((getf options :html)
                (write-string "<pre class=\"ts-highlight\">")
                (ts:write-highlighted-html highlighter tree)
                (format t "</pre>~%"))
               (t
                (ts:write-highlighted-ansi
                 highlighter tree
                 :theme (if (equal theme "256") ts:*ansi-theme-256* ts:*ansi-theme*))))
         0))
     ;; A header would not be HTML.
     :headers (not (getf options :html)))))

(defun command-tags (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let ((tags (ts:tree-tags (file-query options (ts:tree-language tree) "tags")
                               tree)))
       (if (getf options :json)
           (write-json-line
            (object "file" file
                    "tags"
                    (mapcar (lambda (tag)
                              (apply #'object
                                     "name" (ts:tag-name tag)
                                     "kind" (ts:tag-kind tag)
                                     "definition" (json-boolean (ts:tag-definition-p tag))
                                     (append (json-node-position (ts:tag-name-node tag))
                                             (list "line" (ts:tag-line tag)
                                                   "docs" (or (ts:tag-docs tag) :omit)))))
                            tags)))
           (let ((name-width (reduce #'max tags
                                     :key (lambda (tag) (length (ts:tag-name tag)))
                                     :initial-value 4))
                 (kind-width (reduce #'max tags
                                     :key (lambda (tag) (length (ts:tag-kind tag)))
                                     :initial-value 4)))
             (dolist (tag tags)
               (format t "~VA  ~VA  ~:[ref~;def~]  ~A - ~A  ~A~%"
                       name-width (ts:tag-name tag)
                       kind-width (ts:tag-kind tag)
                       (ts:tag-definition-p tag)
                       (format-point (ts:node-start-point (ts:tag-name-node tag)))
                       (format-point (ts:node-end-point (ts:tag-name-node tag)))
                       (ts:tag-line tag)))))
       0))))

(defun command-locals (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let* ((locals (ts:analyze-locals
                     (file-query options (ts:tree-language tree) "locals")
                     (ts:tree-root-node tree)))
            (definitions (ts:locals-definitions locals))
            (references (ts:locals-references locals)))
       (if (getf options :json)
           (write-json-line
            (object "file" file
                    "scopes" (length (ts:locals-scopes locals))
                    "definitions"
                    (mapcar (lambda (definition)
                              (apply #'object
                                     "name" (ts:definition-name definition)
                                     "kind" (or (ts:definition-kind definition) :null)
                                     "hoisted" (json-boolean
                                                (ts:definition-hoisted-p definition))
                                     "references" (length (ts:definition-references
                                                           definition))
                                     (json-node-position (ts:definition-node definition))))
                            definitions)
                    "references"
                    (mapcar (lambda (reference)
                              (let ((definition (ts:reference-definition reference)))
                                (apply #'object
                                       "name" (ts:reference-name reference)
                                       "definition"
                                       (if definition
                                           (json-point (ts:node-start-point
                                                        (ts:definition-node definition)))
                                           :null)
                                       (json-node-position (ts:reference-node reference)))))
                            references)))
           (let ((width (reduce #'max (append (mapcar #'ts:definition-name definitions)
                                              (mapcar #'ts:reference-name references))
                                :key #'length :initial-value 4)))
             (dolist (definition definitions)
               (format t "def  ~VA  ~A  ~@[~A  ~]~D use~:P~%"
                       width (ts:definition-name definition)
                       (format-point (ts:node-start-point (ts:definition-node definition)))
                       (ts:definition-kind definition)
                       (length (ts:definition-references definition))))
             (dolist (reference references)
               (let ((definition (ts:reference-definition reference)))
                 (format t "ref  ~VA  ~A  ~:[not local~;~:*defined at ~A~]~%"
                         width (ts:reference-name reference)
                         (format-point (ts:node-start-point (ts:reference-node reference)))
                         (and definition
                              (format-point (ts:node-start-point
                                             (ts:definition-node definition)))))))))
       0))))

(defun command-folds (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let ((folds (ts:tree-folds (file-query options (ts:tree-language tree) "folds")
                                 tree)))
       (if (getf options :json)
           (write-json-line
            (object "file" file
                    "folds"
                    (mapcar (lambda (fold)
                              (object "start_row" (ts:fold-start-row fold)
                                      "end_row" (ts:fold-end-row fold)
                                      "type" (ts:node-type (ts:fold-node fold))))
                            folds)))
           (dolist (fold folds)
             (format t "rows ~D to ~D  ~A~%" (ts:fold-start-row fold)
                     (ts:fold-end-row fold) (ts:node-type (ts:fold-node fold)))))
       0))))

(defun source-lines (tree)
  "The lines of the text of TREE, without what ends them."
  (uiop:split-string
   (babel:octets-to-string (ts:tree-source tree) :encoding (ts:tree-encoding tree))
   :separator '(#\Newline)))

(defun command-indents (options positional)
  (let ((width (and (getf options :width)
                    (or (ignore-errors (parse-integer (getf options :width)))
                        (usage-error "--width takes a number, not ~S."
                                     (getf options :width))))))
    (when (and width (not (plusp width)))
      (usage-error "--width must be at least 1."))
    (for-each-file
     options positional
     (lambda (file tree)
       (let ((indents (ts:tree-indents
                       (file-query options (ts:tree-language tree) "indents")
                       tree :width width)))
         (if (getf options :json)
             (write-json-line
              (object "file" file
                      "width" (or width :null)
                      "indents" (mapcar (lambda (indent)
                                          (cond ((null indent) :null)
                                                ((consp indent)
                                                 (object "column" (second indent)))
                                                (t indent)))
                                        indents)))
             (loop for indent in indents
                   for line in (source-lines tree)
                   do (format t "~6A ~A~%"
                              (cond ((null indent) "-")
                                    ((consp indent) (format nil "col ~D" (second indent)))
                                    (t indent))
                              (string-right-trim '(#\Return) line))))
         0)))))

(defun command-objects (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let ((objects (ts:tree-text-objects
                     (file-query options (ts:tree-language tree) "textobjects")
                     tree :name (getf options :name))))
       (if (getf options :json)
           (write-json-line
            (object "file" file
                    "objects"
                    (mapcar (lambda (object)
                              (object "name" (ts:text-object-name object)
                                      "start" (json-point (ts:text-object-start-point object))
                                      "end" (json-point (ts:text-object-end-point object))
                                      "start_byte" (ts:text-object-start-byte object)
                                      "end_byte" (ts:text-object-end-byte object)
                                      "text" (ts:text-object-text object tree)))
                            objects)))
           (let ((width (reduce #'max objects
                                :key (lambda (object)
                                       (length (ts:text-object-name object)))
                                :initial-value 4)))
             (dolist (object objects)
               (format t "~VA  ~A - ~A  ~A~%"
                       width (ts:text-object-name object)
                       (format-point (ts:text-object-start-point object))
                       (format-point (ts:text-object-end-point object))
                       (one-line (ts:text-object-text object tree))))))
       0))))

(defun command-injections (options positional)
  (for-each-file
   options positional
   (lambda (file tree)
     (let ((injections (ts:tree-injections
                        (file-query options (ts:tree-language tree) "injections")
                        tree)))
       (if (getf options :json)
           (write-json-line
            (object "file" file
                    "injections"
                    (mapcar (lambda (injection)
                              (object "language" (ts:injection-language injection)
                                      "combined" (json-boolean
                                                  (ts:injection-combined-p injection))
                                      "ranges"
                                      (mapcar (lambda (range)
                                                (object "start" (json-point
                                                                 (ts:range-start-point range))
                                                        "end" (json-point
                                                               (ts:range-end-point range))
                                                        "start_byte" (ts:range-start-byte range)
                                                        "end_byte" (ts:range-end-byte range)))
                                              (ts:injection-ranges injection))
                                      "text" (ts:injection-text injection tree)))
                            injections)))
           (let ((width (reduce #'max injections
                                :key (lambda (injection)
                                       (length (ts:injection-language injection)))
                                :initial-value 4)))
             (dolist (injection injections)
               (let ((ranges (ts:injection-ranges injection)))
                 (format t "~VA  ~A - ~A  ~@[~D ranges  ~]~A~%"
                         width (ts:injection-language injection)
                         (format-point (ts:range-start-point (first ranges)))
                         (format-point (ts:range-end-point (first (last ranges))))
                         (and (rest ranges) (length ranges))
                         (one-line (ts:injection-text injection tree)))))))
       0))))

(defun command-languages (options positional)
  (when positional
    (usage-error "The languages command takes no arguments."))
  (when (getf options :libdir)
    (push (getf options :libdir) ts:*library-directories*))
  (let ((names (ts:available-languages))
        (found '()))
    (dolist (name names)
      (handler-case
          (let ((language (ts:load-language name)))
            (if (getf options :json)
                (push (object "name" name
                              "abi" (ts:language-abi-version language)
                              "version" (if (ts:language-version language)
                                            (format nil "~{~D~^.~}"
                                                    (ts:language-version language))
                                            :null))
                      found)
                (format t "~A~20TABI ~D~@[~30Tversion ~{~D~^.~}~]~%" name
                        (ts:language-abi-version language)
                        (ts:language-version language))))
        (ts:tree-sitter-error (e)
          (if (getf options :json)
              (push (object "name" name "unusable" (princ-to-string e)) found)
              (format t "~A~20Tunusable: ~A~%" name e)))))
    (cond ((getf options :json)
           (write-json-line (object "languages" (nreverse found))))
          ((null names)
           (format t "No grammars found. Install some, or set TREE_SITTER_LIBDIR.~%")))
    0))

(defparameter *commands*
  '(("parse" . command-parse) ("query" . command-query)
    ("highlight" . command-highlight) ("tags" . command-tags)
    ("locals" . command-locals) ("folds" . command-folds)
    ("indents" . command-indents) ("objects" . command-objects)
    ("injections" . command-injections) ("languages" . command-languages)))

(defun run (arguments)
  "Run the driver on the list of command line ARGUMENTS and return the exit
status."
  (clrhash *queries*)
  (handler-case
      (multiple-value-bind (options positional) (parse-arguments arguments)
        (let* ((command (pop positional))
               (function (cdr (assoc command *commands* :test #'equal))))
          (cond ((or (getf options :help) (null command) (string= command "help"))
                 (format t *usage* *program*)
                 (if (or command (getf options :help)) 0 2))
                (function (funcall function options positional))
                (t (usage-error "Unknown command: ~A" command)))))
    (usage-error (e)
      (format *error-output* "~A: ~A~%Try '~A help'.~%" *program* e *program*)
      2)
    (ts:tree-sitter-error (e)
      (format *error-output* "~A: ~A~%" *program* e)
      2)
    (file-error (e)
      (format *error-output* "~A: cannot read ~A~%" *program*
              (uiop:native-namestring (file-error-pathname e)))
      2)))

(defun main ()
  "Entry point of the executable."
  (let ((status
          (handler-case (prog1 (run (uiop:command-line-arguments))
                          (finish-output))
            ;; Output closed early, as in `cl-tree-sitter parse x.py | head'.
            (stream-error () 0)
            #+sbcl (sb-sys:interactive-interrupt () 130))))
    (uiop:quit status)))
