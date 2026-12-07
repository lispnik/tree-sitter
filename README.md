# tree-sitter for Common Lisp

Bindings for the [tree-sitter](https://tree-sitter.github.io/) incremental
parsing library, with a small command line driver.

- `tree-sitter` — the library (package `tree-sitter`, nickname `ts`)
- `tree-sitter/tests` — FiveAM test suite
- `tree-sitter/cli` — the `cl-tree-sitter` executable, built with ASDF's `program-op`

## Requirements

- SBCL and [ocicl](https://github.com/ocicl/ocicl)
- libtree-sitter 0.25 or later, and libffi (tree-sitter passes nodes by value,
  which CFFI does through libffi)
- One grammar per language, as a shared library named `libtree-sitter-NAME`

On macOS: `brew install tree-sitter tree-sitter-python libffi`.

Grammars are looked for in the directories listed in `TREE_SITTER_LIBDIR`
(colon separated), in `ts:*library-directories*`, and then in
`/opt/homebrew/lib`, `/usr/local/lib`, `/opt/local/lib`, `/usr/lib` and
`/usr/lib64`.

## Setup

    make deps     # ocicl install: fetch the Lisp dependencies into ./ocicl
    make test     # run the test suite (needs the Python grammar)
    make build    # build bin/cl-tree-sitter

## Library

```lisp
(asdf:load-system "tree-sitter")

(defvar *tree*
  (ts:parse-string "python" (format nil "def add(a, b):~%    return a + b~%")))

(defvar *root* (ts:tree-root-node *tree*))

(ts:node-sexp *root*)
;; => (:MODULE (:FUNCTION-DEFINITION :NAME (:IDENTIFIER) :PARAMETERS ...))

(let ((function (ts:node-child *root* 0)))
  (ts:node-text (ts:node-child-by-field-name function "name")))
;; => "add"

;; Queries
(let ((query (ts:make-query "python" "(identifier) @id")))
  (mapcar (lambda (capture) (ts:node-text (ts:capture-node capture)))
          (ts:query-captures query *root*)))
;; => ("add" "a" "b" "a" "b")
```

The main entry points:

| Area      | Functions |
|-----------|-----------|
| Languages | `load-language`, `available-languages`, `language-symbol-id`, `language-field-id`, … |
| Parsing   | `parse-string`, `parse-octets`, `parse-file`, `parse-input`, `make-parser`, `(setf parser-included-ranges)` |
| Trees     | `tree-root-node`, `tree-edit`, `tree-changed-ranges`, `tree-copy`, `tree-dot-graph` |
| Nodes     | `node-type`, `node-text`, `node-child`, `node-parent`, `node-child-by-field-name`, `node-start-point`, `node-sexp`, `node-edit`, `do-children`, `do-tree`, … |
| Cursors   | `make-cursor`, `cursor-node`, `cursor-goto-first-child`, `cursor-goto-next-sibling`, … |
| Queries   | `make-query`, `query-matches`, `query-captures`, `do-query-matches`, `define-predicate`, `make-query-cursor` |
| Lookahead | `lookahead-symbol-names`, `make-lookahead-iterator`, `language-next-state` |
| Locals    | `analyze-locals`, `node-local-definition`, `node-local-p`, `node-local-scope`, `definition-references` |
| Highlight | `load-highlighter`, `make-highlighter`, `highlight-tree`, `highlight-string`, `update-highlights`, `write-highlighted-ansi`, `write-highlighted-html` |

Every exported function has a docstring. The raw C API is available in the
package `tree-sitter/ffi`, where `ts_node_child` is `ts-node-child`.

Things to know:

- **Positions are bytes.** Offsets and columns count bytes of the encoded
  source, not characters. Use `node-text` rather than `subseq`.
- **Encodings.** The parse functions take `:encoding`, one of `:utf-8` (the
  default), `:utf-16le` and `:utf-16be`. With UTF-16 every offset and column
  is twice a UTF-16 code unit index, which is what editors that count code
  units need. `node-text` and query predicates decode with the tree's
  encoding (`tree-encoding`).
- **Other encodings.** Pass `:decoder`, a function that reads one character
  from a vector of octets, and name the encoding as Babel knows it:

  ```lisp
  (ts:parse-octets "python" octets
                   :encoding :latin-1
                   :decoder (lambda (octets start end)
                              (declare (ignore end))
                              (values (aref octets start) 1)))
  ```

  It returns the code point (or `NIL` for invalid input) and the number of
  octets used. It runs once per character, so keep it fast.
- **Null nodes are `NIL`.** `node-parent` of the root, a missing child, and so
  on return `NIL`.
- **Memory.** Parsers, trees, cursors and queries are freed by the garbage
  collector, and a node keeps its tree alive. `ts:free` releases an object
  immediately and `ts:with-freeing` does so at the end of a scope; using a
  freed object signals `ts:use-after-free`.
- **Incremental parsing.** Call `tree-edit` with a `make-input-edit`, then
  parse the new text with `:old-tree`. `byte-offset-point` computes the points
  an edit needs, and `node-edit` brings a node you kept up to date.
  `point-edit` and `range-edit` do the same for positions and ranges you hold
  outside a tree.
- **Parsing a buffer.** `parse-input` takes a function instead of a string.
  It is called with a byte offset and the point there, and returns some text
  starting at that offset (a string, or octets in the parse's encoding), or
  `NIL` at the end:

  ```lisp
  (ts:parse-input "python"
                  (lambda (byte-offset point)
                    (declare (ignore point))
                    (my-buffer-text-from byte-offset)))
  ```

- **Cancelling a parse.** All the parse functions take `:progress`, a function
  of the byte offset reached and an error flag. Returning true cancels the
  parse, which then returns `NIL`. A parser object resumes when asked to parse
  the same text again; call `parser-reset` to parse something else.
- **Cancelling a query.** `query-matches`, `query-captures` and
  `do-query-matches` also take `:progress`, a function of the byte offset
  reached. Returning true stops the query; what was found so far is returned,
  with a second value of true. The function is consulted periodically, not
  before every match.
- **Query cursors.** `query-matches` and `query-captures` collect everything.
  To take results one at a time, make a cursor: `make-query-cursor`,
  `query-cursor-exec`, then `query-cursor-next-match` or
  `query-cursor-next-capture` until they return `NIL`. A cursor can be reused
  for many queries.
- **Match limits.** With `:match-limit`, tree-sitter drops matches rather than
  grow without bound. The third value of `query-matches` and `query-captures`
  (and `query-cursor-exceeded-match-limit-p`) is true when that happened.
- **Query ranges.** `:start-byte`/`:end-byte` (or the `-point` versions)
  report matches that overlap the range. `:containing-start-byte`/
  `:containing-end-byte` (and `-point`) report only matches that lie wholly
  inside it. The two can be combined.
- **Debugging.** `tree-dot-graph` returns a tree as Graphviz DOT, and
  `parser-print-dot-graphs` makes a parser log its work to a file.
  `(setf (ts:parser-logger parser) function)` sends the parser's own trace to
  a function of a type (`:parse` or `:lex`) and a message.
- **What was expected here?** `lookahead-symbol-names` lists the symbols valid
  in a parse state, e.g. `(node-parse-state error-node)`.
- **Predicates.** `#eq?`, `#match?`, `#any-of?` and their `not-`/`any-`
  variants are applied to matches. Regular expressions are CL-PPCRE's, which
  differ in small ways from the Rust syntax other tree-sitter hosts use.
  Other predicates are ignored unless you add them with `define-predicate`;
  `query-predicates` returns them all as data.
- **Properties.** `query-property-settings` returns what a pattern declares
  with `#set!`, and `query-property-predicates` what it asserts with `#is?`
  and `#is-not?`, as objects with a key, a value and a capture name.
  `define-property` gives a property a meaning, so that `#is?` and `#is-not?`
  filter matches by it; `local` is built in (see below).

Not bound: WebAssembly grammars and `ts_set_allocator`.

The read callback receives a `TSPoint` by value, which this binding takes as
one 64-bit integer. That matches the arm64 and x86-64 calling conventions;
`parse-input` is not expected to work on 32-bit or big-endian targets.

## Locals

`analyze-locals` runs a *locals query* and works out which definition each
name refers to. The query marks nodes with `@local.scope`,
`@local.definition` (optionally `@local.definition.KIND`),
`@local.definition-value` and `@local.reference`, the convention used by
tree-sitter's own highlighter.

```lisp
(defvar *locals-query*
  (ts:make-query "python" "
    (function_definition) @local.scope
    (parameters (identifier) @local.definition.parameter)
    (assignment left: (identifier) @local.definition.var
                right: (_) @local.definition-value)
    (identifier) @local.reference"))

(defvar *locals* (ts:analyze-locals *locals-query* *root*))

(ts:node-local-definition *locals* some-identifier)   ; where is it defined?
(ts:definition-references definition)                 ; where is it used?
(ts:node-local-scope *locals* some-node)              ; which scope is this in?
```

A reference resolves to the nearest earlier definition of the same name in
its own scope, then in the enclosing ones. A scope pattern with
`(#set! local.scope-inherits false)` does not see enclosing names. As in
tree-sitter's highlighter, a name used before its definition stays
unresolved, so hoisted declarations are not found.

Binding the result to `ts:*locals*` makes `(#is? local)` and
`(#is-not? local)` take effect in other queries, for example to highlight
only the identifiers that are not local variables:

```lisp
(let ((ts:*locals* *locals*))
  (ts:query-captures
   (ts:make-query "python" "((identifier) @variable.builtin (#is-not? local))")
   *root*))
```

Without `ts:*locals*` those assertions are ignored. The tree must have its
source attached.

## Highlighting

A `highlighter` pairs a language with a highlights query and, optionally, a
locals query and an injections query, all written to the conventions of
tree-sitter's own highlighter. `highlight-tree` turns a tree into a flat list
of spans that do not overlap, each with a highlight name such as
`function.builtin`.

```lisp
(defvar *highlighter* (ts:load-highlighter "python"))   ; reads highlights.scm

(multiple-value-bind (spans tree)
    (ts:highlight-string *highlighter* "print(len(xs))  # count")
  (dolist (span spans)
    (format t "~D-~D ~A~%" (ts:span-start-byte span) (ts:span-end-byte span)
            (ts:span-name span)))
  (ts:write-highlighted-ansi *highlighter* tree)     ; coloured, for a terminal
  (ts:write-highlighted-html *highlighter* tree))    ; <span class="ts-...">
```

- **Making one.** `make-highlighter` takes the queries as strings or `query`
  objects. `load-highlighter` reads `highlights.scm`, `locals.scm` and
  `injections.scm` from the language's subdirectory of a query directory:
  those in `ts:*query-directories*`, in `TREE_SITTER_QUERY_DIR`, and
  `share/tree-sitter/queries` next to each library directory (where Homebrew
  puts them). `find-highlighter` does the same by name and remembers the
  result; `register-highlighter` adds your own or an alias.
- **Precedence.** The highlight of the innermost node shows. When several
  patterns match the same node, the last one wins, so put general patterns
  first. Captures beginning with `_` are not highlights.
- **Locals.** With a locals query, a use of a local name is highlighted like
  its definition, and `(#is? local)` / `(#is-not? local)` take effect.
- **Injections.** `@injection.content` marks text in another language, named
  by `@injection.language` or `(#set! injection.language "name")`;
  `injection.self`, `injection.parent`, `injection.combined` and
  `injection.include-children` are honoured. The `:injections` argument is
  the function that finds a highlighter by language name
  (`find-highlighter` by default; `nil` turns injections off). A span's
  `span-language` says which language its text is in.
- **Part of a document.** `:start-byte` and `:end-byte` limit the work and
  the result to a range, such as what is on screen.
- **Rendering.** `write-highlighted-ansi` takes a `:theme`, an alist from
  highlight names to ANSI colour parameters (`ts:*ansi-theme*`), falling back
  from `function.builtin` to `function`. `write-highlighted-html` writes
  class names such as `ts-function-builtin`; the CSS is yours.
  `map-highlighted-text` is the building block for other output.

### Updating highlights after an edit

`update-highlights` brings a list of spans up to date after an edit and an
incremental reparse, highlighting only the stretch that may have changed:

```lisp
(ts:tree-edit tree edit)
(let ((new-tree (ts:parse-string "python" new-source :old-tree tree)))
  (multiple-value-bind (new-spans start end)
      (ts:update-highlights *highlighter* spans tree new-tree edit)
    ;; START and END bound the part of the new document to redraw.
    ...))
```

It takes one `input-edit` or a list of them in the order applied. The
stretch covers the edits, the ranges whose syntax changed, the tokens at its
ends and any injection it touches; spans before it are shared with the old
list and spans after it are moved. Two limits:

- With a locals query the stretch runs to the end of the document, since a
  changed definition alters the highlighting of the uses after it.
- A predicate that tests the text of a node larger than a token is not
  re-evaluated when text inside that node changes without a change of
  syntax.

## Command line driver

    $ bin/cl-tree-sitter parse --text hello.py
    module [0, 0] - [1, 0]
      expression_statement [0, 0] - [0, 5]
        assignment [0, 0] - [0, 5]
          left: identifier [0, 0] - [0, 1] "x"
          right: integer [0, 4] - [0, 5] "1"

    $ bin/cl-tree-sitter query -q '(identifier) @name' hello.py
    pattern 0
      @name [0, 0] - [0, 1] identifier "x"

    $ bin/cl-tree-sitter highlight hello.py           # coloured for a terminal
    $ bin/cl-tree-sitter highlight --html hello.py    # <pre> with <span> classes
    $ bin/cl-tree-sitter highlight -Q ~/queries hello.py

    $ echo 'puts 1' | bin/cl-tree-sitter parse --language ruby --sexp -
    $ bin/cl-tree-sitter languages
    $ bin/cl-tree-sitter help

The language comes from the file extension unless `--language` is given.
The exit status is 1 when the source has syntax errors (which are listed on
standard error) and 2 when something else went wrong.

`highlight` needs the grammar's `highlights.scm`; `-Q DIR` adds a directory
to look in, expecting `DIR/LANGUAGE/highlights.scm`.
