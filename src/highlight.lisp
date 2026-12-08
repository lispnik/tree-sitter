;;;; highlight.lisp -- syntax highlighting
;;;;
;;;; A HIGHLIGHTER pairs a language with up to three queries, written to the
;;;; conventions of tree-sitter's own highlighter:
;;;;
;;;;   highlights  captures name the highlight of a node: @keyword, @string,
;;;;               @function.builtin ...
;;;;   locals      scopes, definitions and references; see locals.lisp
;;;;   injections  @injection.content marks text written in another language,
;;;;               named by an @injection.language capture or by
;;;;               (#set! injection.language "name")
;;;;
;;;; HIGHLIGHT-TREE turns a tree into a flat list of HIGHLIGHT-SPANs, and the
;;;; WRITE-HIGHLIGHTED-* functions render one for a terminal or as HTML.

(in-package #:tree-sitter)

(define-condition highlighter-not-found (tree-sitter-error)
  ((name :initarg :name :reader highlighter-not-found-name)
   (directories :initarg :directories :reader highlighter-not-found-directories))
  (:report (lambda (c stream)
             (format stream "No highlights.scm for ~S in ~:[any query directory~;~:*~{~A~^, ~}~]"
                     (highlighter-not-found-name c)
                     (mapcar #'uiop:native-namestring
                             (highlighter-not-found-directories c))))))

(defclass highlighter ()
  ((language :initarg :language :reader highlighter-language)
   (highlights :initarg :highlights :reader highlighter-highlights
               :documentation "The highlights QUERY.")
   (locals :initarg :locals :initform nil :reader highlighter-locals
           :documentation "The locals QUERY, or NIL.")
   (injections :initarg :injections :initform nil :reader highlighter-injections
               :documentation "The injections QUERY, or NIL.")
   (hoist :initarg :hoist :initform nil :reader highlighter-hoist
          :documentation "Which local definitions are hoisted; see ANALYZE-LOCALS.")
   (text-patterns :initform '() :reader %text-patterns
                  :documentation "Indexes of the highlight patterns with a
predicate that looks at the text of a node.")
   (combined-patterns :initform '() :reader %combined-patterns
                      :documentation "Indexes of the injection patterns that
say injection.combined."))
  (:documentation "Everything needed to highlight one language."))

(defmethod print-object ((highlighter highlighter) stream)
  (print-unreadable-object (highlighter stream :type t)
    (format stream "~A~:[~;, locals~]~:[~;, injections~]"
            (language-name (highlighter-language highlighter))
            (highlighter-locals highlighter)
            (highlighter-injections highlighter))))

(defmethod initialize-instance :after ((highlighter highlighter) &key)
  (let ((query (highlighter-highlights highlighter)))
    (setf (slot-value highlighter 'text-patterns)
          (loop for pattern below (query-pattern-count query)
                when (some (lambda (predicate)
                             (let ((name (first predicate)))
                               (not (or (char= #\! (char name (1- (length name))))
                                        (and (member name '("is?" "is-not?")
                                                     :test #'string=)
                                             (equal "local"
                                                    (find-if #'stringp
                                                             (rest predicate))))))))
                           (query-predicates query pattern))
                  collect pattern)))
  (let ((query (highlighter-injections highlighter)))
    (when query
      (setf (slot-value highlighter 'combined-patterns)
            (combined-pattern-indexes query)))))

(defun make-highlighter (language &key highlights locals injections hoist)
  "A highlighter for LANGUAGE (a LANGUAGE or a language name).  HIGHLIGHTS,
LOCALS and INJECTIONS are each a QUERY or the source of one; only HIGHLIGHTS
is required.  HOIST says which definitions of the locals query are visible
throughout their scope, as for ANALYZE-LOCALS."
  (let ((language (ensure-language language)))
    (flet ((query (designator)
             (etypecase designator
               (null nil)
               (query designator)
               (string (make-query language designator)))))
      (make-instance 'highlighter
                     :language language
                     :highlights (or (query highlights)
                                     (error "A highlighter needs a :HIGHLIGHTS query."))
                     :locals (query locals)
                     :injections (query injections)
                     :hoist hoist))))

;;; ---------------------------------------------------------------------------
;;; Finding highlighters
;;;
;;; Grammars are usually installed with their queries, in a directory named
;;; after the language: .../share/tree-sitter/queries/python/highlights.scm.

(defvar *query-directories* nil
  "Directories searched for query files before the defaults: those named by
the TREE_SITTER_QUERY_DIR environment variable (colon separated) and the
share/tree-sitter/queries directory next to each library directory.  Each
holds one subdirectory per language.")

(defun query-directories ()
  (let ((env (uiop:getenv "TREE_SITTER_QUERY_DIR")))
    (remove-duplicates
     (remove-if-not
      #'uiop:directory-exists-p
      (append (mapcar #'uiop:ensure-directory-pathname *query-directories*)
              (when (and env (plusp (length env)))
                (mapcar #'uiop:ensure-directory-pathname
                        (uiop:split-string env :separator ":")))
              (mapcar (lambda (directory)
                        (merge-pathnames "../share/tree-sitter/queries/" directory))
                      (search-directories))))
     :key #'truename :test #'equal :from-end t)))

(defun read-query-file (directory name)
  (let ((file (merge-pathnames (make-pathname :name name :type "scm") directory)))
    (and (probe-file file)
         (uiop:read-file-string file :external-format :utf-8))))

(define-condition query-file-not-found (tree-sitter-error)
  ((name :initarg :name :reader query-file-not-found-name)
   (file :initarg :file :reader query-file-not-found-file)
   (directories :initarg :directories :reader query-file-not-found-directories))
  (:report (lambda (c stream)
             (format stream "No ~A for ~S in ~:[any query directory~;~:*~{~A~^, ~}~]"
                     (query-file-not-found-file c)
                     (query-file-not-found-name c)
                     (mapcar #'uiop:native-namestring
                             (query-file-not-found-directories c))))))

(defun language-query-directories (language directory)
  "Where the query files of LANGUAGE may be: DIRECTORY alone if it is given,
and otherwise the language's subdirectory of each query directory."
  (if directory
      (list (uiop:ensure-directory-pathname directory))
      (mapcar (lambda (root)
                (merge-pathnames
                 (make-pathname :directory (list :relative (language-name language)))
                 (truename root)))
              (query-directories))))

(defun load-query (language kind &key directory)
  "The QUERY of the given KIND for LANGUAGE (a LANGUAGE or a language name),
read from the file KIND.scm: \"tags\", \"folds\", \"indents\", \"locals\" and so
on.  The file is looked for in DIRECTORY or, without one, in the subdirectory
named after the language in each of the query directories; see
*QUERY-DIRECTORIES*.  Signals QUERY-FILE-NOT-FOUND if there is none."
  (let* ((language (ensure-language language))
         (candidates (language-query-directories language directory))
         (source (some (lambda (candidate) (read-query-file candidate kind))
                       candidates)))
    (unless source
      (error 'query-file-not-found :name (language-name language)
                                   :file (format nil "~A.scm" kind)
                                   :directories candidates))
    (make-query language source)))

(defun load-highlighter (language &key directory hoist)
  "Make a highlighter for LANGUAGE (a LANGUAGE or a language name) from query
files: highlights.scm and, if they exist, locals.scm and injections.scm.  They
are read from DIRECTORY if it is given, and otherwise from the subdirectory
named after the language in one of the query directories; see
*QUERY-DIRECTORIES*.  Signals HIGHLIGHTER-NOT-FOUND if there is no
highlights.scm."
  (let* ((language (ensure-language language))
         (name (language-name language))
         (candidates (language-query-directories language directory))
         (found (find-if (lambda (candidate) (read-query-file candidate "highlights"))
                         candidates)))
    (unless found
      (error 'highlighter-not-found :name name :directories candidates))
    (make-highlighter language
                      :highlights (read-query-file found "highlights")
                      :locals (read-query-file found "locals")
                      :injections (read-query-file found "injections")
                      :hoist hoist)))

(defvar *highlighters* (make-hash-table :test 'equal)
  "Highlighters by language name, as registered or found by FIND-HIGHLIGHTER.")

(define-lock *highlighters-lock* "tree-sitter highlighters")

(defun register-highlighter (highlighter &optional name)
  "Make HIGHLIGHTER the one FIND-HIGHLIGHTER returns for NAME, which defaults
to the name of its language.  Registering under more names gives a language
aliases, such as \"js\" for JavaScript.  Returns HIGHLIGHTER."
  (with-lock (*highlighters-lock*)
    (setf (gethash (normalize-language-name
                    (or name (language-name (highlighter-language highlighter))))
                   *highlighters*)
          highlighter)))

(defun find-highlighter (name)
  "The highlighter for the language NAME, or NIL if there is none.  One that
was registered with REGISTER-HIGHLIGHTER is preferred; failing that, the
language and its query files are loaded and the result is remembered.  This is
how the languages of injections are found by default."
  (let ((name (normalize-language-name name)))
    ;; The lock is held while loading, so that it is done once.
    (with-lock (*highlighters-lock*)
      (or (gethash name *highlighters*)
          (handler-case (register-highlighter (load-highlighter name) name)
            ((or language-error highlighter-not-found) () nil))))))

;;; ---------------------------------------------------------------------------
;;; Spans

(defstruct (highlight-span (:conc-name span-)
                           (:constructor make-highlight-span
                               (start-byte end-byte name language)))
  "A stretch of source text and the NAME of its highlight, such as
\"function.builtin\".  LANGUAGE is the name of the language the text is in,
which differs from the document's inside an injection."
  (start-byte 0 :type fixnum)
  (end-byte 0 :type fixnum)
  (name "" :type string :read-only t)
  (language "" :type string :read-only t))

;;; A candidate is one highlight capture.  Candidates overlap: a string
;;; contains escapes, an injection sits on top of the text that holds it.

(defstruct (candidate (:constructor make-candidate
                          (start end name language layer pattern)))
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (name "" :type string)
  (language "" :type string)
  (layer 0 :type fixnum)                ; injection depth
  (pattern 0 :type fixnum)              ; pattern index within the query
  (rank 0 :type fixnum))

(defun highlight-name-p (name)
  "True if the capture NAME names a highlight.  Names that begin with an
underscore are private to the query, and the local.* and injection.* names
belong to the other two kinds of query."
  (flet ((prefixp (prefix)
           (and (>= (length name) (length prefix))
                (string= prefix name :end2 (length prefix)))))
    (not (or (zerop (length name))
             (char= #\_ (char name 0))
             (prefixp "local.")
             (prefixp "injection.")))))

(defun candidate-precedes-p (a b)
  "The order in which candidates are painted, each over the ones before: by
layer, so that injected code covers its host; then outer nodes before the
nodes inside them; then, for one node, by pattern, so that the last pattern
to match a node wins."
  (macrolet ((compare (&rest clauses)
               (if (null clauses)
                   nil
                   (destructuring-bind ((less a b) &rest more) clauses
                     `(cond ((,less ,a ,b) t)
                            ((,less ,b ,a) nil)
                            (t (compare ,@more)))))))
    (compare (< (candidate-layer a) (candidate-layer b))
             (< (candidate-start a) (candidate-start b))
             (> (candidate-end a) (candidate-end b))
             (< (candidate-pattern a) (candidate-pattern b)))))

(defun flatten-candidates (candidates start-byte end-byte)
  "Turn CANDIDATES into a list of HIGHLIGHT-SPANs that do not overlap, in
document order and clipped to START-BYTE and END-BYTE.  Where candidates
overlap, the one painted last shows."
  (let ((sorted (sort (coerce candidates 'vector) #'candidate-precedes-p))
        (events '())
        (active '())
        (spans '())
        (position 0))
    (loop for candidate across sorted
          for rank from 0
          do (setf (candidate-rank candidate) rank)
             (when (< (candidate-start candidate) (candidate-end candidate))
               (push (list (candidate-start candidate) 1 candidate) events)
               (push (list (candidate-end candidate) 0 candidate) events)))
    ;; At one position, ends come before starts.
    (setf events (sort events (lambda (a b)
                                (or (< (first a) (first b))
                                    (and (= (first a) (first b))
                                         (< (second a) (second b)))))))
    (flet ((emit (from to)
             (let ((from (max from start-byte))
                   (to (min to end-byte)))
               (when (and active (< from to))
                 (let ((top (reduce (lambda (a b)
                                      (if (> (candidate-rank a) (candidate-rank b)) a b))
                                    active))
                       (last (first spans)))
                   (if (and last
                            (= (span-end-byte last) from)
                            (string= (span-name last) (candidate-name top))
                            (string= (span-language last) (candidate-language top)))
                       (setf (span-end-byte last) to)
                       (push (make-highlight-span from to (candidate-name top)
                                                  (candidate-language top))
                             spans)))))))
      (loop for (at kind candidate) in events
            do (when (> at position)
                 (emit position at)
                 (setf position at))
               (if (= kind 1)
                   (push candidate active)
                   (setf active (delete candidate active :count 1)))))
    (nreverse spans)))

;;; ---------------------------------------------------------------------------
;;; Collecting candidates from a tree, and from the trees injected into it

(defparameter *injection-depth-limit* 8
  "How deeply languages may be nested inside each other when highlighting.")

(defun pattern-has-setting-p (query pattern-index key)
  (find key (query-property-settings query pattern-index)
        :key #'property-key :test #'string=))

(defun content-ranges (node include-children)
  "The RANGEs of the text of NODE to parse as an injection: all of it, or
only the parts that do not belong to its children."
  (if (or include-children (zerop (node-child-count node)))
      (list (node-range node))
      (let ((ranges '())
            (byte (node-start-byte node))
            (point (node-start-point node)))
        (flet ((add (end-byte end-point)
                 (when (< byte end-byte)
                   (push (make-range :start-byte byte :start-point point
                                     :end-byte end-byte :end-point end-point)
                         ranges))))
          (do-children (child node)
            (add (node-start-byte child) (node-start-point child))
            (setf byte (node-end-byte child)
                  point (node-end-point child)))
          (add (node-end-byte node) (node-end-point node)))
        (nreverse ranges))))

;;; What is remembered about a tree between one highlighting and the next:
;;; the analysis of its local names, and the trees of the text injected into
;;; it, so that neither is worked out again while the tree is the same, and
;;; so that the injected trees can be parsed incrementally after an edit.

(defstruct (layer (:constructor make-layer (highlighter tree ranges anchor)))
  "A piece of text in another language: its HIGHLIGHTER, the TREE it was
parsed into and the RANGEs of the document it is made of.  ANCHOR is a cons
of the start and end byte of the syntax that makes it an injection: a change
outside that cannot unmake it."
  highlighter tree ranges anchor)

(defstruct (highlighting (:constructor make-highlighting (resolver)))
  resolver
  (locals nil)
  (locals-known nil)
  ;; Layers by the start byte of their first range.
  (layers (make-hash-table)))

(defun highlighting (tree highlighter resolver)
  "The HIGHLIGHTING remembered for TREE and HIGHLIGHTER, made anew if there
is none or if it was for another way of finding injected languages."
  (let ((entry (assoc highlighter (%tree-highlightings tree))))
    (cond ((null entry)
           (let ((state (make-highlighting resolver)))
             (push (cons highlighter state) (%tree-highlightings tree))
             state))
          ((eq resolver (highlighting-resolver (cdr entry)))
           (cdr entry))
          (t
           (let ((state (make-highlighting resolver)))
             ;; The local names are the same whoever finds the languages.
             (setf (highlighting-locals state) (highlighting-locals (cdr entry))
                   (highlighting-locals-known state)
                   (highlighting-locals-known (cdr entry))
                   (cdr entry) state))))))

(defun tree-locals (tree highlighter state)
  "The LOCALS of TREE by the locals query of HIGHLIGHTER, or NIL."
  (when (highlighter-locals highlighter)
    (unless (highlighting-locals-known state)
      (setf (highlighting-locals state)
            (analyze-locals (highlighter-locals highlighter) (tree-root-node tree)
                            :hoist (highlighter-hoist highlighter))
            (highlighting-locals-known state) t))
    (highlighting-locals state)))

(defun all-layers (state)
  (let ((layers '()))
    (maphash (lambda (start found)
               (declare (ignore start))
               (setf layers (append found layers)))
             (highlighting-layers state))
    layers))

(defun add-layer (state layer)
  (push layer (gethash (range-start-byte (first (layer-ranges layer)))
                       (highlighting-layers state)))
  layer)

(defun same-ranges-p (a b)
  (and (= (length a) (length b))
       (every (lambda (x y)
                (and (= (range-start-byte x) (range-start-byte y))
                     (= (range-end-byte x) (range-end-byte y))))
              a b)))

(defun parse-ranges (language tree ranges &optional old-tree)
  "Parse RANGES of the text of TREE with LANGUAGE.  Returns the new tree, or
NIL if that cannot be done."
  (let ((source (or (tree-source tree) (error 'missing-source :tree tree))))
    (with-freeing ((parser (make-parser language)))
      (and (ignore-errors (setf (parser-included-ranges parser) ranges) t)
           (parse-octets parser source :old-tree old-tree
                                       :encoding (tree-encoding tree))))))

(defun parse-layer (target tree ranges &optional old-tree)
  "Parse RANGES of the text of TREE with the language of TARGET."
  (parse-ranges (highlighter-language target) tree ranges old-tree))

(defun ensure-layer (state target tree ranges anchor)
  "The layer of STATE for RANGES of TREE in the language of TARGET, parsed
now if it is not there yet.  NIL if it cannot be parsed."
  (let ((known (find-if (lambda (layer)
                          (and (eq target (layer-highlighter layer))
                               (same-ranges-p ranges (layer-ranges layer))))
                        (gethash (range-start-byte (first ranges))
                                 (highlighting-layers state)))))
    (cond (known
           (setf (layer-anchor known) anchor)
           known)
          (t
           (let ((injected (parse-layer target tree ranges)))
             (and injected
                  (add-layer state (make-layer target injected ranges anchor))))))))

;;; Ranges of bytes, as conses of start and end.

(defun normalize-ranges (ranges &optional (limit most-positive-fixnum))
  "RANGES sorted, with those that touch or overlap joined, the empty ones
dropped and none reaching past LIMIT."
  (let ((result '()))
    (dolist (range (sort (loop for (start . end) in ranges
                               for to = (min end limit)
                               when (< start to) collect (cons start to))
                         #'< :key #'car))
      (if (and result (<= (car range) (cdr (first result))))
          (setf (cdr (first result)) (max (cdr (first result)) (cdr range)))
          (push range result)))
    (nreverse result)))

(defun in-ranges-p (ranges start end)
  "True if bytes START to END meet one of RANGES; RANGES of NIL is everything."
  (or (null ranges)
      (loop for (from . to) in ranges
            thereis (and (< start to) (> end from)
                         t)
            ;; A node of no length counts where it stands.
            thereis (and (= start end) (<= from start) (< start to)))))

(defun node-in-ranges-p (ranges node)
  (in-ranges-p ranges (node-start-byte node) (node-end-byte node)))

(defmacro do-query-ranges ((match query root ranges &rest options) &body body)
  "Run BODY for each match of QUERY under ROOT that meets RANGES, a list of
conses of start and end byte, or everywhere if RANGES is NIL."
  (let ((range (gensym "RANGE")))
    `(dolist (,range (or ,ranges '((nil . nil))))
       (do-query-matches (,match ,query ,root
                                 :start-byte (car ,range)
                                 :end-byte (cdr ,range)
                                 ,@options)
         ,@body))))

(defun combined-pattern-indexes (query)
  "The indexes of the patterns of the injections QUERY that say
injection.combined."
  (loop for pattern below (query-pattern-count query)
        when (pattern-has-setting-p query pattern "injection.combined")
          collect pattern))

(defun clip-ranges (ranges extent)
  "Those parts of RANGES that lie within EXTENT."
  (destructuring-bind (start end start-point end-point) extent
    (loop for range in ranges
          for from = (max start (range-start-byte range))
          for to = (min end (range-end-byte range))
          when (< from to)
            collect (make-range :start-byte from
                                :start-point (if (= from (range-start-byte range))
                                                 (range-start-point range)
                                                 start-point)
                                :end-byte to
                                :end-point (if (= to (range-end-byte range))
                                               (range-end-point range)
                                               end-point)))))

(defun content-node-ranges (query match node include-children document)
  "The RANGEs of NODE, which MATCH captured as @injection.content, to parse:
see CONTENT-RANGES, less what #offset! and #trim! leave out."
  (multiple-value-bind (extent changed)
      (adjusted-extent query match "injection.content" node document)
    (cond ((not changed)
           (content-ranges node include-children))
          ((or include-children (zerop (node-child-count node)))
           (destructuring-bind (start end start-point end-point) extent
             (and (< start end)
                  (list (make-range :start-byte start :start-point start-point
                                    :end-byte end :end-point end-point)))))
          (t
           (clip-ranges (content-ranges node include-children) extent)))))

(defun injection-entries (query root ranges everywhere resolve)
  "The injections that QUERY finds under ROOT and that meet RANGES, as a list
of entries (TARGET ANCHOR . RANGES), one for each piece of text that is to be
parsed on its own.  TARGET is what RESOLVE returns for the language: it is
called with :SELF, :PARENT or :NAME and, for :NAME, the name of the language;
an injection for which it returns NIL is left out.  ANCHOR is a cons of the
start and end byte of the syntax that the query matched.  EVERYWHERE has the
indexes of the patterns whose pieces are to be combined.  A second value has
those of the entries that are combined."
  (let* ((document (make-document (node-tree root)))
         (combined (make-hash-table :test 'equal))
         (touched (make-hash-table :test 'equal))
         (seen (make-hash-table :test 'equal))
         (entries '())
         (combined-entries '())
         ;; The pieces of a combined injection are needed wherever they are.
         (query-ranges (if everywhere nil ranges)))
    (do-query-ranges (match query root query-ranges)
      (let* ((pattern (match-pattern-index match))
             (language-node (match-capture match "injection.language"))
             (setting (pattern-has-setting-p query pattern "injection.language"))
             (target (cond ((pattern-has-setting-p query pattern "injection.self")
                            (funcall resolve :self nil))
                           ((pattern-has-setting-p query pattern "injection.parent")
                            (funcall resolve :parent nil))
                           (language-node
                            (funcall resolve :name
                                     (directed-text query match "injection.language"
                                                    (node-text language-node))))
                           ((and setting (property-value setting))
                            (funcall resolve :name (property-value setting)))))
             (content (loop with include = (pattern-has-setting-p
                                            query pattern "injection.include-children")
                            for node in (match-capture-all match "injection.content")
                            append (content-node-ranges query match node include
                                                        document)))
             ;; The smallest node that holds everything the pattern
             ;; captured: an edit anywhere in it counts, such as one to the
             ;; node that names the language.
             (anchor (let* ((nodes (mapcar #'capture-node (match-captures match)))
                            (from (reduce #'min nodes :key #'node-start-byte))
                            (to (reduce #'max nodes :key #'node-end-byte))
                            (around (node-descendant-for-byte-range root from to)))
                       (if around
                           (cons (node-start-byte around) (node-end-byte around))
                           (cons from to))))
             (meets (in-ranges-p ranges (car anchor) (cdr anchor))))
        (when (and content target)
          (if (member pattern everywhere)
              (let* ((key (cons pattern target))
                     (known (gethash key combined)))
                (setf (gethash key combined)
                      (if known
                          (list* (cons (min (car anchor) (car (first known)))
                                       (max (cdr anchor) (cdr (first known))))
                                 (append (rest known) content))
                          (cons anchor content)))
                (when meets (setf (gethash key touched) t)))
              (let ((key (list target (range-start-byte (first content))
                               (range-end-byte (first content)))))
                (when (and meets (not (gethash key seen)))
                  (setf (gethash key seen) t)
                  (push (list* target anchor content) entries)))))))
    (maphash (lambda (key value)
               (destructuring-bind (anchor . content) value
                 ;; The nodes of text in several pieces reach across what
                 ;; lies between, so that is part of the anchor too.
                 (let* ((content (remove-duplicates
                                  (sort content #'< :key #'range-start-byte)
                                  :key #'range-start-byte))
                        (anchor (cons (min (car anchor)
                                           (range-start-byte (first content)))
                                      (max (cdr anchor)
                                           (range-end-byte (first (last content)))))))
                   (when (or (gethash key touched)
                             (in-ranges-p ranges (car anchor) (cdr anchor)))
                     (let ((entry (list* (cdr key) anchor content)))
                       (push entry entries)
                       (push entry combined-entries))))))
             combined)
    (values entries combined-entries)))

(defun collect-injections (highlighter root parent ranges resolver)
  "The injections under ROOT that meet RANGES by the injections query of
HIGHLIGHTER, as entries (HIGHLIGHTER ANCHOR . RANGES); see INJECTION-ENTRIES."
  (values
   (injection-entries (highlighter-injections highlighter) root ranges
                      (%combined-patterns highlighter)
                      (lambda (kind name)
                        (ecase kind
                          (:self highlighter)
                          (:parent (or parent highlighter))
                          (:name (funcall resolver name)))))))

(defun collect-candidates (highlighter tree depth parent ranges resolver)
  "The highlight candidates of TREE that meet RANGES, a list of conses of
start and end byte or NIL for all of it, including those of the languages
injected into it."
  (let* ((root (tree-root-node tree))
         (language (language-name (highlighter-language highlighter)))
         (state (highlighting tree highlighter resolver))
         (locals (tree-locals tree highlighter state))
         (candidates '())
         ;; The highlight given to each definition, to pass on to its uses.
         (definition-names (make-hash-table)))
    (let ((*locals* locals))
      (do-query-ranges (match (highlighter-highlights highlighter) root ranges)
        (dolist (capture (match-captures match))
          (let ((name (capture-name capture))
                (node (capture-node capture)))
            (when (highlight-name-p name)
              (let ((pattern (match-pattern-index match)))
                (push (make-candidate (node-start-byte node) (node-end-byte node)
                                      name language depth pattern)
                      candidates)
                (when locals
                  (let ((definition (gethash (node-key node)
                                             (%definition-table locals))))
                    (when definition
                      (let ((known (gethash definition definition-names)))
                        (when (or (null known) (>= pattern (car known)))
                          (setf (gethash definition definition-names)
                                (cons pattern name)))))))))))))
    ;; A reference is highlighted like the definition it refers to.
    (when locals
      (flet ((highlight-of (definition)
               (multiple-value-bind (known foundp)
                   (gethash definition definition-names)
                 (cond (foundp known)
                       ((null ranges) nil)
                       (t
                        ;; A definition outside the part being highlighted
                        ;; has not been seen; look at it on its own.
                        (let ((node (definition-node definition))
                              (best nil))
                          (let ((*locals* locals))
                            (do-query-matches (match (highlighter-highlights highlighter)
                                                     root
                                                     :start-byte (node-start-byte node)
                                                     :end-byte (node-end-byte node))
                              (dolist (capture (match-captures match))
                                (when (and (highlight-name-p (capture-name capture))
                                           (node-eq node (capture-node capture))
                                           (or (null best)
                                               (>= (match-pattern-index match)
                                                   (car best))))
                                  (setf best (cons (match-pattern-index match)
                                                   (capture-name capture)))))))
                          (setf (gethash definition definition-names) best)))))))
        (dolist (reference (locals-references locals))
          (let ((definition (reference-definition reference))
                (node (reference-node reference)))
            (when (and definition
                       (node-in-ranges-p ranges node)
                       (not (node-eq node (definition-node definition))))
              (let ((known (highlight-of definition)))
                (when known
                  (push (make-candidate (node-start-byte node) (node-end-byte node)
                                        (cdr known) language depth
                                        most-positive-fixnum)
                        candidates))))))))
    ;; Text in other languages is parsed on its own and laid on top.
    (when (and (highlighter-injections highlighter)
               resolver
               (< depth *injection-depth-limit*))
      (loop for (target anchor . content) in (collect-injections highlighter root
                                                                 parent ranges
                                                                 resolver)
            for layer = (ensure-layer state target tree content anchor)
            when layer
              do (setf candidates
                       (nconc (collect-candidates target (layer-tree layer)
                                                  (1+ depth) highlighter
                                                  ranges resolver)
                              candidates))))
    candidates))

(defun clip-spans (spans ranges)
  "The parts of SPANS, which are in order and do not overlap, that lie in
RANGES, which are likewise."
  (if (null ranges)
      spans
      (let ((result '()))
        (dolist (span spans)
          (loop while (and ranges (<= (cdr (first ranges)) (span-start-byte span)))
                do (pop ranges))
          (loop for (from . to) in ranges
                while (< from (span-end-byte span))
                do (let ((start (max from (span-start-byte span)))
                         (end (min to (span-end-byte span))))
                     (when (< start end)
                       (push (if (and (= start (span-start-byte span))
                                      (= end (span-end-byte span)))
                                 span
                                 (make-highlight-span start end (span-name span)
                                                      (span-language span)))
                             result)))))
        (nreverse result))))

(defun highlight-ranges (highlighter tree ranges resolver)
  (clip-spans (flatten-candidates
               (collect-candidates highlighter tree 0 nil ranges resolver)
               0 most-positive-fixnum)
              ranges))

(defun highlight-tree (highlighter tree
                       &key (injections #'find-highlighter) start-byte end-byte)
  "Highlight TREE and return a list of HIGHLIGHT-SPANs in document order.
The spans do not overlap; text that has no highlight is not covered by any.
TREE may also be a node, to highlight only the text of that node.

Where several highlights apply to the same text, the one for the innermost
node shows.  When several patterns of the highlights query match one node,
the last of them wins, so a query should put general patterns first.

If the highlighter has a locals query, a use of a local name is highlighted
like its definition, and the (#is? local) and (#is-not? local) assertions of
the highlights query take effect.

If it has an injections query, text in another language is highlighted by
that language's highlighter.  INJECTIONS is the function that finds it: it is
called with a language name and returns a HIGHLIGHTER or NIL.  The default is
FIND-HIGHLIGHTER.  Pass NIL to leave injected text alone.

START-BYTE and END-BYTE limit the result to part of the document, such as
what is on screen; the spans are clipped to them.

The analysis of local names and the trees of injected text are kept with the
tree, so highlighting another part of the same tree does not repeat them, and
UPDATE-HIGHLIGHTS can build on them.  To that end, pass the same function as
INJECTIONS each time.

The tree must have its source text attached if there are locals or
injections to work out."
  (let* ((node (if (typep tree 'tree) nil tree))
         (tree (if node (node-tree node) tree))
         (limit (node-end-byte (tree-root-node tree)))
         (start (max (or start-byte 0) (if node (node-start-byte node) 0)))
         (end (min (or end-byte limit) (if node (node-end-byte node) limit) limit)))
    (if (and (zerop start) (= end limit) (not node))
        (highlight-ranges highlighter tree nil
                          (and injections (as-function injections)))
        (and (< start end)
             (highlight-ranges highlighter tree (list (cons start end))
                               (and injections (as-function injections)))))))

(defun highlight-string (highlighter string &rest options
                         &key injections start-byte end-byte)
  "Parse STRING with HIGHLIGHTER's language and highlight it.  Returns the
list of HIGHLIGHT-SPANs and, as a second value, the TREE.  The keyword
arguments are those of HIGHLIGHT-TREE."
  (declare (ignore injections start-byte end-byte))
  (let ((tree (parse-string (highlighter-language highlighter) string)))
    (values (apply #'highlight-tree highlighter tree options) tree)))

;;; ---------------------------------------------------------------------------
;;; Updating spans after an edit
;;;
;;; After an edit and a reparse, most of a document is highlighted as it was.
;;; UPDATE-HIGHLIGHTS works out the ranges that may differ, highlights those
;;; alone, and puts the result among the old spans.

(defun edits-extent (edits)
  "The stretch of the edited document that EDITS, a list of INPUT-EDITs
applied in that order, replaced.  Returns its start and end, in the bytes of
the document as it is after all of them, and the number of bytes by which the
document grew."
  (let ((start nil) (end nil) (growth 0))
    (dolist (edit edits)
      (let* ((from (input-edit-start-byte edit))
             (old-to (input-edit-old-end-byte edit))
             (new-to (input-edit-new-end-byte edit))
             (shift (- new-to old-to)))
        (incf growth shift)
        (cond (start
               ;; Carry the stretch so far across this edit, then add it.
               (setf start (cond ((<= start from) start)
                                 ((>= start old-to) (+ start shift))
                                 (t from))
                     end (cond ((<= end from) end)
                               ((>= end old-to) (+ end shift))
                               (t new-to)))
               (setf start (min start from)
                     end (max end new-to)))
              (t
               (setf start from end new-to)))))
    (values (or start 0) (or end 0) growth)))

(defun token-extent (root position)
  "The start and end of the tokens that touch POSITION, or POSITION twice."
  (let ((start position) (end position)
        (from (node-start-byte root))
        (limit (node-end-byte root)))
    (flet ((look (a b)
             (when (and (<= from a) (<= b limit))
               (let ((node (node-descendant-for-byte-range root a b)))
                 (when (and node (zerop (node-child-count node))
                            (not (node-eq node root)))
                   (setf start (min start (node-start-byte node))
                         end (max end (node-end-byte node))))))))
      (look (1- position) position)
      (look position (1+ position)))
    (values start end)))

(defstruct (update (:constructor make-update (edits start end growth old-source
                                              resolver)))
  "What UPDATE-HIGHLIGHTS knows about a change: the EDITS, the stretch of
the new document they replaced, how much the document grew, the text before
the change and the way injected languages are found."
  edits start end growth old-source resolver)

(defun widen-to-words (octets start end)
  "OCTETS with START moved back and END moved on to the nearest space, tab
or line end, though not by more than a few hundred bytes."
  (flet ((gap-p (i)
           (member (aref octets i) '(32 9 10 13 0))))
    (values octets
            (loop for i downfrom start above (max 0 (- start 256))
                  when (gap-p (1- i)) return i
                  finally (return (max 0 (- start 256))))
            (loop for i from end below (min (length octets) (+ end 256))
                  when (gap-p i) return i
                  finally (return (min (length octets) (+ end 256)))))))

(defun affected-name-p (name encoding haystacks cache)
  "True if NAME occurs as a word in one of HAYSTACKS, which are lists of a
vector of octets with a start and an end.  A word is not preceded by a
letter and not followed by a letter or digit; to err is to say true."
  (multiple-value-bind (known foundp) (gethash name cache)
    (if foundp
        known
        (setf (gethash name cache)
              (let* ((needle (babel:string-to-octets name :encoding encoding))
                     (size (length needle)))
                (flet ((letter-p (octet)
                         (or (<= 97 octet 122) (<= 65 octet 90) (= octet 95)
                             (>= octet 128)))
                       (digit-p (octet) (<= 48 octet 57)))
                  (and (plusp size)
                       (loop for (octets start end) in haystacks
                             thereis
                             (loop for at = (search needle octets :start2 start :end2 end)
                                     then (search needle octets :start2 (1+ at) :end2 end)
                                   while at
                                   thereis
                                   (and (or (= at start)
                                            (not (letter-p (aref octets (1- at))))
                                            (not (letter-p (aref needle 0))))
                                        (or (= (+ at size) end)
                                            (let ((next (aref octets (+ at size)))
                                                  (last (aref needle (1- size))))
                                              (not (and (or (letter-p next) (digit-p next))
                                                        (or (letter-p last)
                                                            (digit-p last))))))))))))))))

(defun move-remembered (tree edits)
  "TREE has been edited with EDITS and is being kept as it is, its text
having moved but not changed.  Move what is remembered about it to match:
the trees of the text injected into it, and so on down."
  (loop for (nil . state) in (%tree-highlightings tree)
        do ;; The analysis of local names holds nodes at their old places.
           (setf (highlighting-locals state) nil
                 (highlighting-locals-known state) nil)
           (let ((layers (all-layers state)))
             (clrhash (highlighting-layers state))
             (dolist (layer layers)
               (dolist (edit edits)
                 (tree-edit (layer-tree layer) edit)
                 (setf (layer-ranges layer)
                       (mapcar (lambda (range) (range-edit range edit))
                               (layer-ranges layer)))
                 ;; Text that was not touched only moves.
                 (let ((shift (- (input-edit-new-end-byte edit)
                                 (input-edit-old-end-byte edit)))
                       (anchor (layer-anchor layer)))
                   (when (>= (car anchor) (input-edit-old-end-byte edit))
                     (setf (layer-anchor layer)
                           (cons (+ (car anchor) shift) (+ (cdr anchor) shift))))))
               (setf (tree-source (layer-tree layer)) (tree-source tree))
               (move-remembered (layer-tree layer) edits)
               (add-layer state layer)))))

(defun update-layer (highlighter old-tree new-tree update depth)
  "Work out what an edit changed in the highlighting of one tree and of the
text injected into it.  OLD-TREE is the tree before, already edited, and
NEW-TREE the tree after.  Brings what is remembered about OLD-TREE over to
NEW-TREE and returns the ranges of the new document, as conses of start and
end byte, whose highlighting may have changed."
  (let* ((root (tree-root-node new-tree))
         (resolver (update-resolver update))
         (hull-start (update-start update))
         (hull-end (update-end update))
         (dirty '())
         (state (highlighting new-tree highlighter resolver)))
    (flet ((dirty (start end)
             (when (< start end) (push (cons start end) dirty)))
           (dirty-node (node)
             (push (cons (node-start-byte node) (node-end-byte node)) dirty)))
      ;; The text that was replaced, out to the ends of the tokens it touches.
      (multiple-value-bind (from ignore) (token-extent root hull-start)
        (declare (ignore ignore))
        (multiple-value-bind (ignore to) (token-extent root hull-end)
          (declare (ignore ignore))
          (if (zerop depth)
              (dirty (min from hull-start) (max to hull-end (1+ hull-start)))
              (dirty from to))))
      ;; And the tokens it touched before, which the edited old tree still
      ;; has, at the place they are now.
      (let ((old-root (tree-root-node old-tree)))
        (multiple-value-bind (from ignore) (token-extent old-root hull-start)
          (declare (ignore ignore))
          (multiple-value-bind (ignore to) (token-extent old-root hull-end)
            (declare (ignore ignore))
            (dirty from to))))
      ;; What the parser found to be different.
      (dolist (range (tree-changed-ranges old-tree new-tree))
        (dirty (range-start-byte range) (range-end-byte range)))
      ;; Nodes whose highlight depends on their text, where that changed.
      (when (%text-patterns highlighter)
        (do-query-matches (match (highlighter-highlights highlighter) root
                                 :predicates nil
                                 :start-byte hull-start
                                 :end-byte (max hull-end (1+ hull-start)))
          (when (member (match-pattern-index match) (%text-patterns highlighter))
            (dolist (capture (match-captures match))
              (dirty-node (capture-node capture))))))
      ;; Uses of the local names that the change may have defined or undefined.
      (when (highlighter-locals highlighter)
        (let* ((locals (tree-locals new-tree highlighter state))
               (source (tree-source new-tree))
               (old-source (update-old-source update))
               (old-entry (assoc highlighter (%tree-highlightings old-tree)))
               (old-locals (and old-entry
                                (highlighting-locals-known (cdr old-entry))
                                (highlighting-locals (cdr old-entry))))
               (so-far (normalize-ranges dirty (length source)))
               (size (reduce #'+ so-far :key (lambda (r) (- (cdr r) (car r)))))
               (growth (update-growth update))
               (old-end (- hull-end growth)))
          (cond
            ((> (* 2 size) (- (node-end-byte root) (node-start-byte root)))
             ;; With this much changed there is no point in being exact.
             (dirty-node root))
            (old-locals
             ;; The names whose definitions the change touched, before or
             ;; after: only the uses of those can have changed their meaning.
             (let ((names (make-hash-table :test 'equal)))
               (flet ((touched-p (extent old)
                        (and extent
                             (destructuring-bind (from . to) extent
                               (if (not old)
                                   (in-ranges-p so-far from to)
                                   ;; Where the old place is now.
                                   (cond ((<= to hull-start)
                                          (in-ranges-p so-far from to))
                                         ((>= from old-end)
                                          (in-ranges-p so-far (+ from growth)
                                                       (+ to growth)))
                                         (t t)))))))
                 (dolist (definition (locals-definitions locals))
                   (when (or (touched-p (definition-extent definition) nil)
                             (touched-p (definition-value-extent definition) nil))
                     (setf (gethash (definition-name definition) names) t)))
                 (dolist (definition (locals-definitions old-locals))
                   (when (or (touched-p (definition-extent definition) t)
                             (touched-p (definition-value-extent definition) t))
                     (setf (gethash (definition-name definition) names) t))))
               (when (plusp (hash-table-count names))
                 (dolist (reference (locals-references locals))
                   (let ((node (reference-node reference)))
                     (when (and (gethash (reference-name reference) names)
                                (not (node-in-ranges-p so-far node)))
                       (dirty-node node)))))))
            ((null old-source)
             ;; Nothing is known of how things stood before.
             (dirty-node root))
            (t
             ;; The analysis of the old tree is not to hand, but its text is:
             ;; go by the words in what was replaced and in what there is
             ;; now, each widened to whole words, since a name may have lost
             ;; or gained only a part.
             (let ((haystacks
                     (cons (multiple-value-list
                            (widen-to-words
                             old-source
                             (min hull-start (length old-source))
                             (min (max hull-start old-end) (length old-source))))
                           (loop for (from . to) in so-far
                                 collect (multiple-value-list
                                          (widen-to-words source from to)))))
                   (cache (make-hash-table :test 'equal))
                   (encoding (tree-encoding new-tree)))
               (dolist (reference (locals-references locals))
                 (let ((node (reference-node reference)))
                   (when (and (not (node-in-ranges-p so-far node))
                              (affected-name-p (reference-name reference)
                                               encoding haystacks cache))
                     (dirty-node node)))))))))
      ;; Text in other languages.
      (when (and (highlighter-injections highlighter)
                 resolver
                 (< depth *injection-depth-limit*))
        (let* ((old-entry (assoc highlighter (%tree-highlightings old-tree)))
               (known (and old-entry
                           (eq resolver (highlighting-resolver (cdr old-entry)))))
               (old-layers (and known (all-layers (cdr old-entry)))))
          (cond
            ((not known)
             ;; Nothing is remembered of how this text was highlighted, so
             ;; there is no telling what injections it had.
             (dirty-node root))
            (t
             ;; Bring the old layers into the coordinates of the new document.
             (dolist (layer old-layers)
               (dolist (edit (update-edits update))
                 (tree-edit (layer-tree layer) edit)
                 (setf (layer-ranges layer)
                       (mapcar (lambda (range) (range-edit range edit))
                               (layer-ranges layer)))
                 (let* ((from (input-edit-start-byte edit))
                        (old-to (input-edit-old-end-byte edit))
                        (new-to (input-edit-new-end-byte edit))
                        (shift (- new-to old-to))
                        (anchor (layer-anchor layer)))
                   (setf (layer-anchor layer)
                         (cons (cond ((<= (car anchor) from) (car anchor))
                                     ((>= (car anchor) old-to) (+ (car anchor) shift))
                                     (t from))
                               (cond ((<= (cdr anchor) from) (cdr anchor))
                                     ((>= (cdr anchor) old-to) (+ (cdr anchor) shift))
                                     (t new-to)))))))
             (let* ((here (normalize-ranges dirty))
                    (entries (collect-injections highlighter root nil here resolver))
                    (used '()))
               (flet ((dirty-ranges (ranges)
                        (dolist (range ranges)
                          (dirty (range-start-byte range) (range-end-byte range))))
                      (dirty-extent (ranges)
                        (dirty (range-start-byte (first ranges))
                               (range-end-byte (first (last ranges)))))
                      (touched-p (layer)
                        (or (in-ranges-p here (car (layer-anchor layer))
                                         (max (cdr (layer-anchor layer))
                                              (1+ (car (layer-anchor layer)))))
                            (some (lambda (range)
                                    (in-ranges-p here (range-start-byte range)
                                                 (range-end-byte range)))
                                  (layer-ranges layer)))))
                 (loop for (target anchor . content) in entries
                       do (let ((old (find-if
                                      (lambda (layer)
                                        (and (eq target (layer-highlighter layer))
                                             (not (member layer used))
                                             (some (lambda (range)
                                                     (and (< (range-start-byte range)
                                                             (range-end-byte
                                                              (first content)))
                                                          (> (range-end-byte range)
                                                             (range-start-byte
                                                              (first content)))))
                                                   (layer-ranges layer))))
                                      old-layers)))
                            (cond
                              ;; Text in one piece is parsed again from the
                              ;; tree it had.
                              ((and old
                                    (null (rest content))
                                    (null (rest (layer-ranges old))))
                               (push old used)
                               (let ((injected (parse-layer target new-tree content
                                                            (layer-tree old))))
                                 (cond (injected
                                        (unless (same-ranges-p content
                                                               (layer-ranges old))
                                          (dirty-ranges content)
                                          (dirty-ranges (layer-ranges old)))
                                        (setf dirty
                                              (nconc (update-layer target
                                                                   (layer-tree old)
                                                                   injected update
                                                                   (1+ depth))
                                                     dirty))
                                        (add-layer state
                                                   (make-layer target injected
                                                               content anchor)))
                                       (t
                                        (dirty-extent content)
                                        (dirty-extent (layer-ranges old))))))
                              (t
                               ;; New here, or in several pieces, whose nodes
                               ;; reach across what lies between: start again.
                               (dirty (car anchor) (cdr anchor))
                               (dirty-extent content)))))
                 (dolist (layer old-layers)
                   (unless (member layer used)
                     (cond ((touched-p layer)
                            ;; Gone, or to be started again.
                            (dirty-extent (layer-ranges layer)))
                           (t
                            ;; As it was, somewhere else perhaps.
                            (setf (tree-source (layer-tree layer))
                                  (tree-source new-tree))
                            (move-remembered (layer-tree layer)
                                             (update-edits update))
                            (add-layer state layer))))))))))))
    dirty))

(defun update-highlights (highlighter spans old-tree new-tree edits
                          &key (injections #'find-highlighter))
  "Bring SPANS, the result of highlighting OLD-TREE, up to date for NEW-TREE
without highlighting the whole document again.

OLD-TREE is the tree SPANS were made from, since edited with TREE-EDIT;
NEW-TREE is the result of parsing the changed text with OLD-TREE as its
:OLD-TREE.  EDITS is the INPUT-EDIT that was applied, or a list of them in
the order they were applied.  INJECTIONS is as for HIGHLIGHT-TREE and must be
what SPANS were made with.

Returns the new list of spans, which shares the unchanged spans at its start
with SPANS.  The further values say what was highlighted afresh: the start
and the end byte of the part of the new document that holds it all, and the
list of the ranges themselves, as conses of start and end byte.  Highlights
outside those ranges are the same as before, though they may have moved.

The ranges cover the edits, the tokens at their ends, the ranges whose
syntax changed, the nodes that a predicate of the highlights query tests if
their text changed, the uses of local names that the change may have defined
or undefined, and within injected text the same again, the injected trees
being parsed incrementally as well."
  (let* ((edits (if (listp edits) edits (list edits)))
         (resolver (and injections (as-function injections)))
         (limit (node-end-byte (tree-root-node new-tree))))
    (multiple-value-bind (hull-start hull-end growth) (edits-extent edits)
      (setf hull-end (min hull-end limit)
            hull-start (min hull-start hull-end))
      (let* ((update (make-update edits hull-start hull-end growth
                                  (%tree-edited-source old-tree) resolver))
             (ranges (normalize-ranges
                      (update-layer highlighter old-tree new-tree update 0)
                      limit))
             (fresh (and ranges
                         (highlight-ranges highlighter new-tree ranges resolver)))
             (old-end (- hull-end growth))
             (kept '())
             (result '()))
        ;; The old spans, moved to where they are in the new document, less
        ;; the text that was replaced.
        (dolist (span spans)
          (let ((start (span-start-byte span))
                (end (span-end-byte span)))
            (cond ((<= end hull-start)
                   (push span kept))
                  (t
                   (when (< start hull-start)
                     (push (make-highlight-span start hull-start (span-name span)
                                                (span-language span))
                           kept))
                   (when (> end old-end)
                     (push (make-highlight-span (+ growth (max start old-end))
                                                (+ growth end)
                                                (span-name span)
                                                (span-language span))
                           kept))))))
        (setf kept (nreverse kept))
        ;; Take out what was highlighted afresh, and put the new spans in.
        (flet ((add (span)
                 (let ((last (first result)))
                   (if (and last
                            (= (span-end-byte last) (span-start-byte span))
                            (string= (span-name last) (span-name span))
                            (string= (span-language last) (span-language span)))
                       (setf (first result)
                             (make-highlight-span (span-start-byte last)
                                                  (span-end-byte span)
                                                  (span-name span)
                                                  (span-language span)))
                       (push span result)))))
          (let ((gaps (let ((gaps '()) (position 0))
                        (loop for (from . to) in ranges
                              do (when (< position from)
                                   (push (cons position from) gaps))
                                 (setf position to))
                        (push (cons position most-positive-fixnum) gaps)
                        (nreverse gaps))))
            (let ((old (clip-spans kept gaps)))
              (loop while (or old fresh)
                    do (if (and old
                                (or (null fresh)
                                    (< (span-start-byte (first old))
                                       (span-start-byte (first fresh)))))
                           (add (pop old))
                           (add (pop fresh)))))))
        (values (nreverse result)
                (if ranges (car (first ranges)) hull-start)
                (if ranges (cdr (first (last ranges))) hull-start)
                ranges)))))

;;; ---------------------------------------------------------------------------
;;; Rendering

(defun map-highlighted-text (function highlighter tree &rest options
                             &key injections start-byte end-byte)
  "Call FUNCTION on each piece of the text of TREE in turn, with the piece as
a string and its HIGHLIGHT-SPAN, or NIL for text that has no highlight.  The
pieces together are the whole text, or the part between START-BYTE and
END-BYTE.  The keyword arguments are those of HIGHLIGHT-TREE."
  (declare (ignore injections))
  (let* ((tree (if (typep tree 'tree) tree (node-tree tree)))
         (source (or (tree-source tree) (error 'missing-source :tree tree)))
         (encoding (tree-encoding tree))
         (position (or start-byte 0))
         (end (min (or end-byte (length source)) (length source))))
    (flet ((piece (to span)
             (when (< position to)
               (funcall function
                        (babel:octets-to-string source :start position :end to
                                                       :encoding encoding)
                        span)
               (setf position to))))
      (dolist (span (apply #'highlight-tree highlighter tree options))
        (piece (min end (span-start-byte span)) nil)
        (piece (min end (span-end-byte span)) span))
      (piece end nil)))
  (values))

(defun find-style (theme name)
  "The entry of the alist THEME for the highlight NAME, or for the nearest
more general name: \"function.builtin\" falls back on \"function\"."
  (loop
    (let ((entry (assoc name theme :test #'string=)))
      (when entry (return (cdr entry))))
    (let ((dot (position #\. name :from-end t)))
      (unless dot (return nil))
      (setf name (subseq name 0 dot)))))

(defparameter *ansi-theme*
  '(("comment" . "90")
    ("string" . "32")
    ("string.special" . "36")
    ("escape" . "36")
    ("number" . "33")
    ("constant" . "33")
    ("constant.builtin" . "1;33")
    ("keyword" . "35")
    ("function" . "34")
    ("function.builtin" . "1;34")
    ("constructor" . "36")
    ("type" . "36")
    ("tag" . "31")
    ("attribute" . "33")
    ("variable.parameter" . "4")
    ("variable.builtin" . "1")
    ("punctuation.special" . "31"))
  "The default theme of WRITE-HIGHLIGHTED-ANSI: an alist from highlight names
to the parameters of an ANSI colour sequence.  A highlight without an entry
uses that of the nearest more general name, and is plain if there is none.")

(defun write-highlighted-ansi (highlighter tree
                               &rest options
                               &key (stream *standard-output*) (theme *ansi-theme*)
                                 injections start-byte end-byte)
  "Write the text of TREE to STREAM, coloured for a terminal with ANSI escape
sequences chosen from THEME; see *ANSI-THEME*.  The other keyword arguments
are those of HIGHLIGHT-TREE."
  (declare (ignore injections start-byte end-byte))
  (let ((options (copy-list options)))
    (remf options :stream)
    (remf options :theme)
    (apply #'map-highlighted-text
           (lambda (text span)
             (let ((style (and span (find-style theme (span-name span)))))
               (if style
                   (format stream "~C[~Am~A~C[0m" #\Escape style text #\Escape)
                   (write-string text stream))))
           highlighter tree options)))

(defun write-html-escaped (text stream)
  (loop for char across text
        do (case char
             (#\& (write-string "&amp;" stream))
             (#\< (write-string "&lt;" stream))
             (#\> (write-string "&gt;" stream))
             (#\" (write-string "&quot;" stream))
             (t (write-char char stream)))))

(defun write-highlighted-html (highlighter tree
                               &rest options
                               &key (stream *standard-output*) (class-prefix "ts-")
                                 injections start-byte end-byte)
  "Write the text of TREE to STREAM as HTML.  Highlighted text is wrapped in
<span class=\"...\"> elements whose class is CLASS-PREFIX followed by the
highlight name with its dots turned into hyphens, as in ts-function-builtin.
The output is meant to go inside a <pre> element.  The other keyword
arguments are those of HIGHLIGHT-TREE."
  (declare (ignore injections start-byte end-byte))
  (let ((options (copy-list options)))
    (remf options :stream)
    (remf options :class-prefix)
    (apply #'map-highlighted-text
           (lambda (text span)
             (cond (span
                    (format stream "<span class=\"~A~A\">" class-prefix
                            (substitute #\- #\. (span-name span)))
                    (write-html-escaped text stream)
                    (write-string "</span>" stream))
                   (t
                    (write-html-escaped text stream))))
           highlighter tree options)))

;;; ---------------------------------------------------------------------------
;;; Themes

(defparameter *ansi-theme-256*
  '(("comment" . "38;5;245")
    ("string" . "38;5;71")
    ("string.special" . "38;5;73")
    ("escape" . "38;5;73")
    ("number" . "38;5;173")
    ("constant" . "38;5;173")
    ("constant.builtin" . "1;38;5;173")
    ("keyword" . "38;5;133")
    ("operator" . "38;5;246")
    ("function" . "38;5;68")
    ("function.builtin" . "1;38;5;68")
    ("function.method" . "38;5;75")
    ("constructor" . "38;5;37")
    ("type" . "38;5;37")
    ("tag" . "38;5;167")
    ("attribute" . "38;5;179")
    ("property" . "38;5;110")
    ("variable.parameter" . "38;5;180")
    ("variable.builtin" . "1")
    ("punctuation.special" . "38;5;167"))
  "A theme for WRITE-HIGHLIGHTED-ANSI that uses the 256 colour palette.")

(defparameter *html-theme*
  '(("comment" . "color: #6a737d; font-style: italic")
    ("string" . "color: #22863a")
    ("string.special" . "color: #0b7285")
    ("escape" . "color: #0b7285")
    ("number" . "color: #b3540a")
    ("constant" . "color: #b3540a")
    ("constant.builtin" . "color: #b3540a; font-weight: bold")
    ("keyword" . "color: #a626a4")
    ("operator" . "color: #57606a")
    ("function" . "color: #1f5fbf")
    ("function.builtin" . "color: #1f5fbf; font-weight: bold")
    ("constructor" . "color: #0f7b8a")
    ("type" . "color: #0f7b8a")
    ("tag" . "color: #c2362f")
    ("attribute" . "color: #9a6700")
    ("property" . "color: #3b5b92")
    ("variable.parameter" . "font-style: italic")
    ("variable.builtin" . "font-weight: bold")
    ("punctuation.special" . "color: #c2362f"))
  "The default theme of WRITE-HIGHLIGHT-STYLESHEET, for a light background:
an alist from highlight names to CSS declarations.")

(defparameter *html-theme-dark*
  '(("comment" . "color: #8b949e; font-style: italic")
    ("string" . "color: #7ee787")
    ("string.special" . "color: #76e3ea")
    ("escape" . "color: #76e3ea")
    ("number" . "color: #ffa657")
    ("constant" . "color: #ffa657")
    ("constant.builtin" . "color: #ffa657; font-weight: bold")
    ("keyword" . "color: #d2a8ff")
    ("operator" . "color: #a5adb8")
    ("function" . "color: #79c0ff")
    ("function.builtin" . "color: #79c0ff; font-weight: bold")
    ("constructor" . "color: #56d4dd")
    ("type" . "color: #56d4dd")
    ("tag" . "color: #ff7b72")
    ("attribute" . "color: #e3b341")
    ("property" . "color: #a5c8f0")
    ("variable.parameter" . "font-style: italic")
    ("variable.builtin" . "font-weight: bold")
    ("punctuation.special" . "color: #ff7b72"))
  "A theme for WRITE-HIGHLIGHT-STYLESHEET for a dark background.")

(defun write-highlight-stylesheet (&key (stream *standard-output*)
                                     (theme *html-theme*) (class-prefix "ts-"))
  "Write to STREAM the CSS rules that give the output of
WRITE-HIGHLIGHTED-HTML the look of THEME, an alist from highlight names to
CSS declarations; see *HTML-THEME*.  A rule for a name applies to the more
specific names under it as well, unless they have a rule of their own: the
one for \"function\" also colours function.builtin.  CLASS-PREFIX must be
the one given to WRITE-HIGHLIGHTED-HTML."
  ;; General names first, so that specific ones override them.
  (dolist (entry (stable-sort (copy-list theme) #'<
                              :key (lambda (entry) (count #\. (car entry)))))
    (let ((class (concatenate 'string class-prefix
                              (substitute #\- #\. (car entry)))))
      (format stream ".~A, [class^=\"~A-\"] { ~A; }~%" class class (cdr entry)))))
