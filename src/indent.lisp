;;;; indent.lisp -- how far each line should be indented
;;;;
;;;; An indents query, in the manner of nvim-treesitter, captures
;;;;
;;;;   @indent.begin    a node whose inner lines are indented one level
;;;;   @indent.branch   a node that starts a line at the level of the node
;;;;                    around it, such as else or a closing bracket
;;;;   @indent.dedent   a node after which lines are indented one level less
;;;;   @indent.end      a node that closes an @indent.begin, such as end
;;;;   @indent.zero     a node that starts in the first column
;;;;   @indent.ignore   a node whose inner lines are not indented at all
;;;;   @indent.auto     a node whose inner lines are to be left as they are
;;;;   @indent.align    a node whose inner lines line up with what follows its
;;;;                    opening delimiter, or are indented one level if the
;;;;                    delimiter is the last thing on its line
;;;;
;;;; A pattern for @indent.begin may say (#set! indent.immediate) to indent
;;;; even when the node has not yet grown past its first line, and
;;;; (#set! indent.start_at_same_line) to count on its own first line too.
;;;; A pattern for @indent.align may name the delimiters, as the types of
;;;; children of the node, with (#set! indent.open_delimiter "(") and
;;;; (#set! indent.close_delimiter ")"); without them the node itself stands
;;;; for both.  (#set! indent.increment 2) lines up that many columns past
;;;; the opening delimiter in place of one, and
;;;; (#set! indent.avoid_last_matching_next 1) pushes the line that closes
;;;; the node one level further in when it would otherwise sit where the
;;;; lines after it go.  The rules are those of nvim-treesitter.

(in-package #:tree-sitter)

(defstruct (alignment (:constructor make-alignment
                          (open close increment avoid pattern)))
  "What a pattern says of an @indent.align node."
  open close (increment 1) avoid (pattern 0))

(defun pattern-alignment (settings pattern)
  (flet ((value (key)
           (let ((setting (find key settings :key #'property-key :test #'string=)))
             (and setting (or (property-value setting) "")))))
    (make-alignment (value "indent.open_delimiter")
                    (value "indent.close_delimiter")
                    (or (let ((increment (value "indent.increment")))
                          (and increment
                               (ignore-errors (parse-integer increment))))
                        1)
                    (and (value "indent.avoid_last_matching_next") t)
                    pattern)))

(defun indent-roles (query root)
  "A table from the id of each node the indents QUERY captures under ROOT to
the list of its roles, as keywords.  A second table has the ALIGNMENT of each
node captured as @indent.align."
  (let ((roles (make-hash-table))
        (alignments (make-hash-table)))
    (do-query-matches (match query root)
      (let ((settings (query-property-settings query (match-pattern-index match))))
        (dolist (capture (match-captures match))
          (let* ((name (capture-name capture))
                 (role (cond ((string= name "indent.begin") :begin)
                             ((string= name "indent.branch") :branch)
                             ((string= name "indent.dedent") :dedent)
                             ((string= name "indent.end") :end)
                             ((string= name "indent.zero") :zero)
                             ((string= name "indent.ignore") :ignore)
                             ((string= name "indent.auto") :auto))))
            (when (string= name "indent.align")
              ;; Of several patterns for one node the last one in the query
              ;; counts.
              (let* ((key (node-key (capture-node capture)))
                     (known (gethash key alignments))
                     (pattern (match-pattern-index match)))
                (when (or (null known) (>= pattern (alignment-pattern known)))
                  (setf (gethash key alignments)
                        (pattern-alignment settings pattern)))))
            (when role
              (let ((key (node-key (capture-node capture))))
                (pushnew role (gethash key roles))
                (when (eq role :begin)
                  (dolist (setting settings)
                    (cond ((string= (property-key setting) "indent.immediate")
                           (pushnew :immediate (gethash key roles)))
                          ((string= (property-key setting) "indent.start_at_same_line")
                           (pushnew :same-line (gethash key roles))))))))))))
    (values roles alignments)))

(defun node-at-byte (root byte width)
  (node-descendant-for-byte-range root byte (min (+ byte width) (node-end-byte root))))

(defun find-delimiter (node type lines width)
  "The first child of NODE of TYPE, and whether nothing but spaces and more
of the same follows it on its line."
  (do-children (child node)
    (when (string= type (node-type child))
      (let* ((source (tree-source (node-tree node)))
             (big-endian (eq (tree-encoding (node-tree node)) :utf-16be))
             (line (aref lines (point-row (node-start-point child))))
             (codes (map 'list #'char-code type)))
        (return-from find-delimiter
          (values child
                  (loop for i from (node-end-byte child) below (cdr line) by width
                        for unit = (if (= width 1)
                                       (aref source i)
                                       (if big-endian
                                           (+ (ash (aref source i) 8)
                                              (aref source (1+ i)))
                                           (+ (aref source i)
                                              (ash (aref source (1+ i)) 8))))
                        always (or (member unit '(32 9)) (member unit codes)))))))))

(defun indent-level (roles alignments root lines starts row step base)
  "The indentation of line ROW: NIL to leave the line as it is, a number of
columns if STEP, the width of one level, is given, and otherwise a number of
levels or a list (:COLUMN N) for a line that lines up with column N.  BASE
is what the indentation starts from."
  (let* ((tree (node-tree root))
         (width (if (member (tree-encoding tree) '(:utf-16le :utf-16be)) 2 1))
         (one (or step 1))
         (line (aref lines row))
         (blank (= (car line) (cdr line)))
         (node
           (if (not blank)
               (node-at-byte root (car line) width)
               ;; A blank line goes by the end of the last line with text:
               ;; it is inside whatever is still open there.
               (let ((previous (loop for r from (1- row) downto 0
                                     unless (= (car (aref lines r)) (cdr (aref lines r)))
                                       return r)))
                 (if (null previous)
                     (return-from indent-level base)
                     (let ((last (node-at-byte root
                                               (- (cdr (aref lines previous)) width)
                                               width)))
                       (if (and last (member :end (gethash (node-key last) roles)))
                           (node-at-byte root (car line) width)
                           last))))))
         (level base)
         (processed '()))
    ;; A line that begins with a node pinned to the first column.
    (unless blank
      (loop for candidate = node then (node-parent candidate)
            while (and candidate
                       (= (node-start-byte candidate) (node-start-byte node)))
            when (member :zero (gethash (node-key candidate) roles))
              do (return-from indent-level 0)))
    (loop while node
          do (let* ((key (node-key node))
                    (node-roles (gethash key roles))
                    (alignment (gethash key alignments))
                    (start-row (point-row (node-start-point node)))
                    (end-row (point-row (node-end-point node)))
                    (begin (member :begin node-roles))
                    (inside (and (< start-row row) (<= row end-row)))
                    (done (member start-row processed))
                    (in-error (and (not done)
                                   (let ((parent (node-parent node)))
                                     (and parent (node-has-error-p parent)))))
                    (counted nil))
               (when (and (not begin) (not alignment) inside (member :auto node-roles))
                 (return-from indent-level nil))
               (when (and (not begin) inside (member :ignore node-roles))
                 (return-from indent-level 0))
               (when (and (not done)
                          (or (and (member :branch node-roles) (= start-row row))
                              (and (member :dedent node-roles) (/= start-row row))))
                 (decf level one)
                 (setf counted t))
               (when (and (not done)
                          begin
                          (or (/= start-row end-row)
                              (member :immediate node-roles)
                              in-error)
                          (or (/= start-row row) (member :same-line node-roles)))
                 (incf level one)
                 (setf counted t))
               ;; Inside an error the alignment of a child, such as an
               ;; opening bracket that was never closed, counts for the node.
               (when (and in-error (not alignment))
                 (do-children (child node)
                   (let ((found (gethash (node-key child) alignments)))
                     (when found
                       (setf alignment found
                             (gethash key alignments) found)
                       (return)))))
               (when (and (not done)
                          alignment
                          (or (/= start-row end-row) in-error)
                          (/= start-row row))
                 (multiple-value-bind (open open-last)
                     (if (alignment-open alignment)
                         (find-delimiter node (alignment-open alignment) lines width)
                         node)
                   (multiple-value-bind (close close-last)
                       (if (alignment-close alignment)
                           (find-delimiter node (alignment-close alignment) lines width)
                           node)
                     (when open
                       (let* ((open-row (point-row (node-start-point open)))
                              (close-row (and close
                                              (point-row (node-start-point close))))
                              (absolute nil))
                         (cond (open-last
                                ;; Nothing follows the opening delimiter: the
                                ;; lines hang one level in, up to the closing
                                ;; one if that ends its line too.
                                (incf level one)
                                (when (and close-last close-row (< close-row row))
                                  (setf level (max (- level one) 0))))
                               ((and close-last close-row
                                     (/= open-row close-row)
                                     (< close-row row))
                                (setf level (max (- level one) 0)))
                               (t
                                (setf level (+ (floor (point-column
                                                       (node-start-point open))
                                                      width)
                                               (alignment-increment alignment))
                                      absolute t)))
                         ;; The line that closes the node, kept apart from
                         ;; the lines that follow it.
                         (when (and step
                                    (alignment-avoid alignment)
                                    close-row
                                    (/= close-row open-row)
                                    (= close-row row)
                                    (<= level
                                        (+ (floor (- (car (aref lines open-row))
                                                     (aref starts open-row))
                                                  width)
                                           step)))
                           (incf level step))
                         (setf counted t)
                         (when absolute
                           ;; A column is not added to by the nodes around.
                           (return-from indent-level
                             (if step level (list :column level)))))))))
               (when counted (push start-row processed))
               (setf node (node-parent node))))
    (max 0 level)))

(defstruct (indenter (:constructor make-indenter (root roles alignments base)))
  "What is needed to indent the lines of one syntax tree."
  root roles alignments base)

(defun tree-indenter (query tree lines starts step &optional around)
  "The INDENTER for TREE by the indents QUERY.  AROUND is the indenter of the
document that TREE is injected into, if it is."
  (let ((root (tree-root-node tree)))
    (multiple-value-bind (roles alignments) (indent-roles query root)
      (make-indenter
       root roles alignments
       ;; A tree that does not start where the document does is text in
       ;; another language: it is indented from the line it starts on.
       (if (plusp (node-start-byte root))
           (let ((row (min (point-row (node-start-point root))
                           (1- (length lines))))
                 (width (if (member (tree-encoding tree) '(:utf-16le :utf-16be))
                            2
                            1)))
             (cond (step
                    ;; Where that line is.
                    (floor (- (car (aref lines row)) (aref starts row)) width))
                   (around
                    ;; In levels, where the document says that line goes.
                    (let ((level (indent-level (indenter-roles around)
                                               (indenter-alignments around)
                                               (indenter-root around)
                                               lines starts row nil
                                               (indenter-base around))))
                      (if (integerp level) level 0)))
                   (t 0)))
           0)))))

(defun indenter-covers-p (indenter row)
  "True if line ROW starts within the tree of INDENTER."
  (let* ((root (indenter-root indenter))
         (start (node-start-point root))
         (end (node-end-point root)))
    (and (or (< (point-row start) row)
             (and (= (point-row start) row) (zerop (point-column start))))
         (<= row (point-row end)))))

(defun tree-indents (query tree &key (start-row 0) end-row width injected queries)
  "The indentation that the indents QUERY gives each line of TREE, as a list
with one entry per line from START-ROW up to but not including END-ROW, which
defaults to the number of lines.  The tree must have its source text attached.

With WIDTH, the number of columns in one level of indentation, an entry is
the column the line should start in, or NIL for a line that is to be left as
it is.

Without WIDTH an entry is a number of levels, to be multiplied by the width
of one level; NIL; or, for a line that an @indent.align node lines up with
its opening delimiter, a list (:COLUMN N).  The
indent.avoid_last_matching_next property needs WIDTH and is passed over
without it.

INJECTED is a list of conses of an injection and its syntax tree, as
INJECTED-TREES returns, and QUERIES a function from a LANGUAGE to its indents
query, or NIL.  With both, a line that starts inside text in another
language is indented by the query of that language, in the smallest such
tree that has one.  The lines of an injected tree are indented from the line
it starts on: with WIDTH from the column that line is at, and without it from
the level QUERY gives that line.  With WIDTH that goes for TREE itself too if
it is an injected tree; ask only for the rows it covers.

Columns count bytes of UTF-8, or code units of UTF-16, from the start of the
line, with a tab as one."
  (let ((tree (if (typep tree 'tree) tree (node-tree tree))))
    (multiple-value-bind (lines starts) (source-lines tree)
      (let* ((main (tree-indenter query tree lines starts width))
             (others (and queries
                          (loop for (nil . injected-tree) in injected
                                for inner = (funcall queries
                                                     (tree-language injected-tree))
                                when inner
                                  collect (tree-indenter inner injected-tree
                                                         lines starts width main)))))
        (flet ((size (indenter)
                 (let ((root (indenter-root indenter)))
                   (- (node-end-byte root) (node-start-byte root)))))
          (loop for row from start-row below (min (or end-row (length lines))
                                                  (length lines))
                collect (let ((indenter main))
                          (dolist (other others)
                            (when (and (indenter-covers-p other row)
                                       (or (eq indenter main)
                                           (<= (size other) (size indenter))))
                              (setf indenter other)))
                          (indent-level (indenter-roles indenter)
                                        (indenter-alignments indenter)
                                        (indenter-root indenter)
                                        lines starts row width
                                        (indenter-base indenter)))))))))

(defun line-indent (query tree row &key width injected queries)
  "The indentation that the indents QUERY gives line ROW of TREE, or NIL if
the line is to be left as it is.  See TREE-INDENTS, which is the one to use
for many lines, for the other arguments and for what the result can be."
  (first (tree-indents query tree :start-row row :end-row (1+ row) :width width
                                  :injected injected :queries queries)))
