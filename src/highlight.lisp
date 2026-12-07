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
  (let ((query (highlighter-injections highlighter)))
    (when query
      (setf (slot-value highlighter 'combined-patterns)
            (loop for pattern below (query-pattern-count query)
                  when (find "injection.combined"
                             (query-property-settings query pattern)
                             :key #'property-key :test #'string=)
                    collect pattern)))))

(defun make-highlighter (language &key highlights locals injections)
  "A highlighter for LANGUAGE (a LANGUAGE or a language name).  HIGHLIGHTS,
LOCALS and INJECTIONS are each a QUERY or the source of one; only HIGHLIGHTS
is required."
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
                     :injections (query injections)))))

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

(defun load-highlighter (language &key directory)
  "Make a highlighter for LANGUAGE (a LANGUAGE or a language name) from query
files: highlights.scm and, if they exist, locals.scm and injections.scm.  They
are read from DIRECTORY if it is given, and otherwise from the subdirectory
named after the language in one of the query directories; see
*QUERY-DIRECTORIES*.  Signals HIGHLIGHTER-NOT-FOUND if there is no
highlights.scm."
  (let* ((language (ensure-language language))
         (name (language-name language))
         (candidates (if directory
                         (list (uiop:ensure-directory-pathname directory))
                         (mapcar (lambda (root)
                                   (merge-pathnames
                                    (make-pathname :directory (list :relative name))
                                    (truename root)))
                                 (query-directories))))
         (found (find-if (lambda (candidate) (read-query-file candidate "highlights"))
                         candidates)))
    (unless found
      (error 'highlighter-not-found :name name :directories candidates))
    (make-highlighter language
                      :highlights (read-query-file found "highlights")
                      :locals (read-query-file found "locals")
                      :injections (read-query-file found "injections"))))

(defvar *highlighters* (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t)
  "Highlighters by language name, as registered or found by FIND-HIGHLIGHTER.")

(defun register-highlighter (highlighter &optional name)
  "Make HIGHLIGHTER the one FIND-HIGHLIGHTER returns for NAME, which defaults
to the name of its language.  Registering under more names gives a language
aliases, such as \"js\" for JavaScript.  Returns HIGHLIGHTER."
  (setf (gethash (normalize-language-name
                  (or name (language-name (highlighter-language highlighter))))
                 *highlighters*)
        highlighter))

(defun find-highlighter (name)
  "The highlighter for the language NAME, or NIL if there is none.  One that
was registered with REGISTER-HIGHLIGHTER is preferred; failing that, the
language and its query files are loaded and the result is remembered.  This is
how the languages of injections are found by default."
  (let ((name (normalize-language-name name)))
    (or (gethash name *highlighters*)
        (handler-case (register-highlighter (load-highlighter name) name)
          ((or language-error highlighter-not-found) () nil)))))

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

(defun collect-injections (highlighter root parent options)
  "The injections under ROOT, as a list of (HIGHLIGHTER . RANGES) entries,
one for each piece of text that is to be parsed on its own."
  (let ((query (highlighter-injections highlighter))
        (resolver (getf options :injections))
        (combined (make-hash-table :test 'equal))
        (entries '())
        ;; The pieces of a combined injection are needed wherever they are.
        (everywhere (%combined-patterns highlighter)))
    (do-query-matches (match query root
                             :start-byte (and (not everywhere)
                                              (getf options :start-byte))
                             :end-byte (and (not everywhere)
                                            (getf options :end-byte)))
      (let* ((pattern (match-pattern-index match))
             (language-node (match-capture match "injection.language"))
             (setting (pattern-has-setting-p query pattern "injection.language"))
             (target (cond ((pattern-has-setting-p query pattern "injection.self")
                            highlighter)
                           ((pattern-has-setting-p query pattern "injection.parent")
                            (or parent highlighter))
                           (language-node
                            (funcall resolver (node-text language-node)))
                           ((and setting (property-value setting))
                            (funcall resolver (property-value setting)))))
             (ranges (loop with include = (pattern-has-setting-p
                                           query pattern "injection.include-children")
                           for node in (match-capture-all match "injection.content")
                           append (content-ranges node include))))
        (when (and target ranges)
          (if (pattern-has-setting-p query pattern "injection.combined")
              (let ((key (cons pattern target)))
                (setf (gethash key combined)
                      (append (gethash key combined) ranges)))
              (push (cons target ranges) entries)))))
    (maphash (lambda (key ranges)
               (push (cons (cdr key)
                           (remove-duplicates
                            (sort ranges #'< :key #'range-start-byte)
                            :key #'range-start-byte))
                     entries))
             combined)
    entries))

(defun collect-candidates (highlighter root layer parent options)
  "The highlight candidates for the tree under ROOT, including those of the
languages injected into it."
  (let* ((language (language-name (highlighter-language highlighter)))
         (locals (and (highlighter-locals highlighter)
                      (analyze-locals (highlighter-locals highlighter) root)))
         (candidates '())
         ;; The highlight given to each definition, to pass on to its uses.
         (definition-names (make-hash-table)))
    (let ((*locals* locals))
      (do-query-matches (match (highlighter-highlights highlighter) root
                               :start-byte (getf options :start-byte)
                               :end-byte (getf options :end-byte))
        (dolist (capture (match-captures match))
          (let ((name (capture-name capture))
                (node (capture-node capture)))
            (when (highlight-name-p name)
              (let ((pattern (match-pattern-index match)))
                (push (make-candidate (node-start-byte node) (node-end-byte node)
                                      name language layer pattern)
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
      (let ((from (or (getf options :start-byte) 0))
            (to (or (getf options :end-byte) most-positive-fixnum)))
        (flet ((highlight-of (definition)
                 ;; A definition outside the part being highlighted has not
                 ;; been seen; look at it on its own.
                 (multiple-value-bind (known foundp)
                     (gethash definition definition-names)
                   (if foundp
                       known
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
                         (setf (gethash definition definition-names) best))))))
          (dolist (reference (locals-references locals))
            (let ((definition (reference-definition reference))
                  (node (reference-node reference)))
              (when (and definition
                         (< (node-start-byte node) to)
                         (> (node-end-byte node) from)
                         (not (node-eq node (definition-node definition))))
                (let ((known (highlight-of definition)))
                  (when known
                    (push (make-candidate (node-start-byte node) (node-end-byte node)
                                          (cdr known) language layer
                                          most-positive-fixnum)
                          candidates)))))))))
    ;; Text in other languages is parsed on its own and laid on top.
    (when (and (highlighter-injections highlighter)
               (getf options :injections)
               (< layer *injection-depth-limit*))
      (let ((tree (node-tree root)))
        (unless (tree-source tree)
          (error 'missing-source :tree tree))
        (loop for (target . ranges) in (collect-injections highlighter root parent
                                                           options)
              do (with-freeing ((parser (make-parser (highlighter-language target))))
                   (when (ignore-errors
                          (setf (parser-included-ranges parser) ranges))
                     (with-freeing ((injected (parse-octets
                                               parser (tree-source tree)
                                               :encoding (tree-encoding tree))))
                       (setf candidates
                             (nconc (collect-candidates target
                                                        (tree-root-node injected)
                                                        (1+ layer) highlighter
                                                        options)
                                    candidates))))))))
    candidates))

(defun highlight-tree (highlighter tree
                       &key (injections #'find-highlighter) start-byte end-byte)
  "Highlight TREE, a TREE or a node, and return a list of HIGHLIGHT-SPANs in
document order.  The spans do not overlap; text that has no highlight is not
covered by any.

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

The tree must have its source text attached if there are locals or
injections to work out."
  (let ((root (if (typep tree 'tree) (tree-root-node tree) tree)))
    (flatten-candidates
     (collect-candidates highlighter root 0 nil
                         (list :injections (and injections (as-function injections))
                               :start-byte start-byte :end-byte end-byte))
     (or start-byte 0)
     (or end-byte most-positive-fixnum))))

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
;;; UPDATE-HIGHLIGHTS works out the stretch that may differ, highlights that
;;; alone, and puts the result between the old spans on either side of it.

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
        (limit (node-end-byte root)))
    (flet ((look (from to)
             (when (and (<= 0 from) (<= to limit))
               (let ((node (node-descendant-for-byte-range root from to)))
                 (when (and node (zerop (node-child-count node))
                            (not (node-eq node root)))
                   (setf start (min start (node-start-byte node))
                         end (max end (node-end-byte node))))))))
      (look (1- position) position)
      (look position (1+ position)))
    (values start end)))

(defun injections-extent (highlighter root start end)
  "START and END widened to take in the whole of every injection that
reaches into them, since a change to injected text may change the
highlighting of all of it."
  (let ((query (highlighter-injections highlighter))
        (everywhere (%combined-patterns highlighter))
        (pieces (make-hash-table))     ; pattern -> (touched from to)
        (new-start start) (new-end end))
    (when query
      ;; Predicates are left out: one that used to hold may have stopped
      ;; holding because of the edit, and then the injection is gone.
      (do-query-matches (match query root
                               :predicates nil
                               :start-byte (and (not everywhere) start)
                               :end-byte (and (not everywhere) (max end (1+ start))))
        (let ((pattern (match-pattern-index match))
              ;; An edit to any node of the pattern, such as the one that
              ;; names the language, counts.
              (touched (some (lambda (capture)
                               (let ((node (capture-node capture)))
                                 (and (<= (node-start-byte node) end)
                                      (>= (node-end-byte node) start))))
                             (match-captures match))))
          (dolist (node (match-capture-all match "injection.content"))
            (let* ((from (node-start-byte node))
                   (to (node-end-byte node)))
              (if (member pattern everywhere)
                  (let ((entry (or (gethash pattern pieces)
                                   (setf (gethash pattern pieces)
                                         (list nil from to)))))
                    (setf (first entry) (or (first entry) touched)
                          (second entry) (min (second entry) from)
                          (third entry) (max (third entry) to)))
                  (when touched
                    (setf new-start (min new-start from)
                          new-end (max new-end to))))))))
      (maphash (lambda (pattern entry)
                 (declare (ignore pattern))
                 (when (first entry)
                   (setf new-start (min new-start (second entry))
                         new-end (max new-end (third entry)))))
               pieces))
    (values new-start new-end)))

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
with SPANS, and as second and third values the start and end byte of the
stretch of the new document that was highlighted afresh.  Highlights outside
that stretch are the same as before, though those after it have moved.

The stretch covers the edits, the ranges whose syntax changed, the tokens at
its ends and any injection it touches.  If the highlighter has a locals
query, it runs to the end of the document, because a change to a definition
alters the highlighting of the uses that follow.  Not taken into account is
a predicate that tests the text of a node larger than a token: text edited
inside such a node, without a change to the syntax, leaves the highlight of
the rest of that node as it was."
  (let ((root (tree-root-node new-tree))
        (edits (if (listp edits) edits (list edits))))
    (multiple-value-bind (start end growth) (edits-extent edits)
      ;; What the parser found to be different.
      (dolist (range (tree-changed-ranges old-tree new-tree))
        (setf start (min start (range-start-byte range))
              end (max end (range-end-byte range))))
      (setf end (min end (node-end-byte root)))
      ;; The tokens at either end.
      (let ((from (token-extent root start)))
        (multiple-value-bind (ignore to) (token-extent root end)
          (declare (ignore ignore))
          (setf start (min start from)
                end (max end to))))
      (when injections
        (multiple-value-setq (start end)
          (injections-extent highlighter root start end)))
      (let* ((to-the-end (and (highlighter-locals highlighter) t))
             (old-end (- end growth))
             (fresh (highlight-tree highlighter new-tree
                                    :injections injections
                                    :start-byte start
                                    :end-byte (if to-the-end nil end)))
             (result '())
             (rest-of-old '()))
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
          ;; The old spans before the stretch ...
          (loop for rest on spans
                for span = (first rest)
                while (< (span-start-byte span) start)
                do (cond ((<= (span-end-byte span) start)
                          (push span result))
                         (t
                          ;; One that reaches into the stretch is cut short,
                          ;; and may have a part beyond it as well.
                          (push (make-highlight-span (span-start-byte span) start
                                                     (span-name span)
                                                     (span-language span))
                                result)
                          (return (setf rest-of-old rest))))
                finally (setf rest-of-old rest))
          ;; ... the new ones for it ...
          (mapc #'add fresh)
          ;; ... and the old ones after it, moved.
          (unless to-the-end
            (dolist (span rest-of-old)
              (when (> (span-end-byte span) old-end)
                (add (make-highlight-span
                      (+ growth (max old-end (span-start-byte span)))
                      (+ growth (span-end-byte span))
                      (span-name span) (span-language span)))))))
        (values (nreverse result)
                start
                (if to-the-end (node-end-byte root) end))))))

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
