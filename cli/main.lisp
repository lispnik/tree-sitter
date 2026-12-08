;;;; cli/main.lisp -- command line driver for the tree-sitter bindings
;;;;
;;;; Build the executable with (asdf:make "tree-sitter/cli").

(defpackage #:tree-sitter/cli
  (:use #:cl)
  (:local-nicknames (#:ts #:tree-sitter))
  (:export #:main #:run))

(in-package #:tree-sitter/cli)

(defparameter *program* "cl-tree-sitter")

(defparameter *usage* "Usage: ~A <command> [options]

Commands:
  parse [options] FILE     Print the syntax tree of FILE
  query [options] FILE     Run a query on FILE and print its captures
  highlight [options] FILE Print FILE with syntax highlighting
  tags [options] FILE      List the names FILE defines and uses
  languages                List the grammars that can be loaded
  help                     Show this message

FILE may be - to read standard input (then --language is required).

Options for parse, query and highlight:
  -l, --language NAME      Grammar to use (default: from the file extension)
  -L, --libdir DIR         Also look for grammar libraries in DIR

Options for parse:
  -a, --all                Include anonymous nodes such as punctuation
  -t, --text               Show the source text of leaf nodes
  -s, --sexp               Print a compact S-expression instead of a tree

Options for query:
  -q, --query PATTERN      The query, as a string
  -f, --query-file PATH    Read the query from a file

Options for highlight and tags:
  -Q, --queries DIR        Also look for query files in DIR/LANGUAGE/

Options for highlight:
      --html               Write HTML instead of colouring for a terminal
      --standalone         With --html, write a whole page with its stylesheet
      --theme NAME         256 for a terminal with 256 colours; with
                           --standalone, light (the default) or dark

Grammars are shared libraries named libtree-sitter-NAME, searched for in the
directories of TREE_SITTER_LIBDIR and in the usual library directories.
Highlighting needs the grammar's highlights.scm and tags its tags.scm, searched for in the
directories of TREE_SITTER_QUERY_DIR and in share/tree-sitter/queries next to
the library directories.

Exit status: 0 on success, 1 if the source has syntax errors, 2 on failure.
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

(defun parse-input (options positional)
  "Parse the file named on the command line.  Returns the tree."
  (unless (= 1 (length positional))
    (usage-error "Expected exactly one FILE argument."))
  (let* ((file (first positional))
         (language (or (getf options :language) (language-for-file file))))
    (when (getf options :libdir)
      (push (getf options :libdir) ts:*library-directories*))
    (ts:parse-octets (ts:load-language language) (read-octets file))))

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

(defun command-parse (options positional)
  (let* ((tree (parse-input options positional))
         (root (ts:tree-root-node tree)))
    (if (getf options :sexp)
        (format t "~A~%" (ts:node-string root))
        (print-tree root *standard-output*
                    :all (getf options :all) :text (getf options :text)))
    (if (ts:node-has-error-p root)
        (progn (finish-output)
               (report-errors root (first positional))
               1)
        0)))

(defun command-query (options positional)
  (let ((source (cond ((and (getf options :query) (getf options :query-file))
                       (usage-error "Give either --query or --query-file, not both."))
                      ((getf options :query))
                      ((getf options :query-file)
                       (uiop:read-file-string (getf options :query-file)
                                              :external-format :utf-8))
                      (t (usage-error "A query is required: use --query or --query-file.")))))
    (let* ((tree (parse-input options positional))
           (root (ts:tree-root-node tree))
           (query (ts:make-query (ts:tree-language tree) source)))
      (ts:do-query-matches (match query root)
        (format t "pattern ~D~%" (ts:match-pattern-index match))
        (dolist (capture (ts:match-captures match))
          (let ((node (ts:capture-node capture)))
            (format t "  @~A ~A - ~A ~A ~S~%"
                    (ts:capture-name capture)
                    (format-point (ts:node-start-point node))
                    (format-point (ts:node-end-point node))
                    (ts:node-type node)
                    (one-line (ts:node-text node))))))
      0)))

(defun command-highlight (options positional)
  (when (getf options :queries)
    (push (getf options :queries) ts:*query-directories*))
  (let* ((tree (parse-input options positional))
         (language (ts:tree-language tree))
         (highlighter (or (ts:find-highlighter (ts:language-name language))
                          ;; Report where the query file was looked for.
                          (ts:load-highlighter language))))
    (let ((theme (getf options :theme)))
      (unless (member theme '(nil "256" "light" "dark") :test #'equal)
        (usage-error (format nil "Unknown theme ~S: use 256, light or dark." theme)))
      (cond ((and (getf options :html) (getf options :standalone))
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
              :theme (if (equal theme "256") ts:*ansi-theme-256* ts:*ansi-theme*)))))
    0))

(defun command-tags (options positional)
  (when (getf options :queries)
    (push (getf options :queries) ts:*query-directories*))
  (let* ((tree (parse-input options positional))
         (tags (ts:tree-tags (ts:load-query (ts:tree-language tree) "tags") tree))
         (name-width (reduce #'max tags :key (lambda (tag) (length (ts:tag-name tag)))
                                        :initial-value 4))
         (kind-width (reduce #'max tags :key (lambda (tag) (length (ts:tag-kind tag)))
                                        :initial-value 4)))
    (dolist (tag tags)
      (format t "~VA  ~VA  ~:[ref~;def~]  ~A - ~A  ~A~%"
              name-width (ts:tag-name tag)
              kind-width (ts:tag-kind tag)
              (ts:tag-definition-p tag)
              (format-point (ts:node-start-point (ts:tag-name-node tag)))
              (format-point (ts:node-end-point (ts:tag-name-node tag)))
              (ts:tag-line tag)))
    0))

(defun command-languages (options positional)
  (when positional
    (usage-error "The languages command takes no arguments."))
  (when (getf options :libdir)
    (push (getf options :libdir) ts:*library-directories*))
  (let ((names (ts:available-languages)))
    (if names
        (dolist (name names)
          (handler-case
              (let ((language (ts:load-language name)))
                (format t "~A~20TABI ~D~@[~30Tversion ~{~D~^.~}~]~%" name
                        (ts:language-abi-version language)
                        (ts:language-version language)))
            (ts:tree-sitter-error (e)
              (format t "~A~20Tunusable: ~A~%" name e))))
        (format t "No grammars found. Install some, or set TREE_SITTER_LIBDIR.~%"))
    0))

(defun run (arguments)
  "Run the driver on the list of command line ARGUMENTS and return the exit
status."
  (handler-case
      (multiple-value-bind (options positional) (parse-arguments arguments)
        (let ((command (pop positional)))
          (cond ((or (getf options :help) (null command) (string= command "help"))
                 (format t *usage* *program*)
                 (if (or command (getf options :help)) 0 2))
                ((string= command "parse") (command-parse options positional))
                ((string= command "query") (command-query options positional))
                ((string= command "highlight") (command-highlight options positional))
                ((string= command "tags") (command-tags options positional))
                ((string= command "languages") (command-languages options positional))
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
