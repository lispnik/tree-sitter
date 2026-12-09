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

On Debian 13 the packaged tree-sitter is too old; `.github/scripts/linux-setup.sh`
builds the library and the Python and Ruby grammars from source, as CI does.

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
| Highlight | `load-highlighter`, `make-highlighter`, `highlight-tree`, `highlight-string`, `update-highlights`, `write-highlighted-ansi`, `write-highlighted-html`, `write-highlight-stylesheet` |
| Tags      | `tree-tags`, `tag-name`, `tag-kind`, `tag-definition-p`, `tag-docs` |
| Folds     | `tree-folds`, `fold-start-row`, `fold-end-row` |
| Indents   | `tree-indents`, `line-indent` |
| Text objects | `tree-text-objects`, `text-object-at`, `next-text-object`, `previous-text-object` |
| Injections | `tree-injections`, `parse-injection`, `injected-trees` |
| Query files | `load-query`, `*query-directories*` |
| Characters | `character-byte-offset`, `byte-character-offset`, `character-point`, `make-string-edit`, `node-character-range` |

Every exported function has a docstring. The raw C API is available in the
package `tree-sitter/ffi`, where `ts_node_child` is `ts-node-child`.

Things to know:

- **Positions are bytes.** Offsets and columns count bytes of the encoded
  source, not characters. Use `node-text` rather than `subseq`, and see
  [Characters and bytes](#characters-and-bytes) for converting.
- **Threads.** Languages, queries and highlighters can be shared between
  threads; see [Threads](#threads) for what cannot.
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
  So are the ones that queries written for Neovim use: `#lua-match?`,
  `#contains?`, `#has-ancestor?` and `#has-parent?`, with their `not-`
  variants. Lua patterns are translated; one that uses `%b` or `%f` lets
  every match through.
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
unresolved, unless the definition is hoisted.

Two extensions of this library, for what the convention leaves out:

- **Hoisting.** A hoisted definition is visible throughout its scope, like a
  function declaration in JavaScript. `(ts:analyze-locals query root :hoist
  '("function"))` hoists `@local.definition.function`; `:hoist t` hoists
  everything; a pattern can say `(#set! local.definition-hoisted)`. An
  earlier definition in the same scope still wins over a hoisted one.
- **Whose scope.** A definition belongs to the innermost scope around it.
  The name of a function lies inside the function's own scope, so say
  `(#set! local.definition-scope "parent")` to give it to the scope outside,
  or `"global"` for the outermost.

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
  `:hoist` is passed on to `analyze-locals`.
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
  highlight names to ANSI colour parameters, falling back from
  `function.builtin` to `function`: `ts:*ansi-theme*` uses the 16 basic
  colours and `ts:*ansi-theme-256*` the 256 colour palette.
  `write-highlighted-html` writes class names such as `ts-function-builtin`,
  and `write-highlight-stylesheet` writes the CSS for them from
  `ts:*html-theme*` (light), `ts:*html-theme-dark*` or an alist of your own.
  `map-highlighted-text` is the building block for other output.
- **What is remembered.** The analysis of local names and the trees of
  injected text are kept with the tree. Highlighting another part of the
  same tree does not repeat them, and `update-highlights` builds on them, so
  pass the same `:injections` function each time.

### Updating highlights after an edit

`update-highlights` brings a list of spans up to date after an edit and an
incremental reparse, highlighting only what may have changed:

```lisp
(ts:tree-edit tree edit)
(let ((new-tree (ts:parse-string "python" new-source :old-tree tree)))
  (multiple-value-bind (new-spans start end ranges)
      (ts:update-highlights *highlighter* spans tree new-tree edit)
    ;; RANGES lists what was highlighted afresh, as (start . end) byte
    ;; pairs; START and END bound them all.
    ...))
```

It takes one `input-edit` or a list of them in the order applied. What it
highlights afresh:

- the edited text, out to the ends of the tokens it touched;
- the ranges whose syntax changed;
- nodes that a predicate of the highlights query tests, if their text
  changed, however large they are;
- with a locals query, the uses of names that the change may have defined or
  undefined, wherever they are, and nothing else;
- within injected text the same again. The injected trees are kept and
  parsed incrementally, so an edit inside a large injection does not parse
  or highlight all of it.

Everything else is carried over: spans before the first change are shared
with the old list and later ones are moved.

What it still costs: the locals query is run over the whole new tree on each
update; several edits passed together are treated as one stretch from the
first to the last; and text injected in several pieces
(`injection.combined`) is parsed and highlighted from scratch whenever an
edit falls anywhere between its first piece and its last.

## Tags

`tree-tags` lists the names a document defines and uses, by a *tags query*
in the convention of tree-sitter's tags tool: `@definition.KIND` or
`@reference.KIND` on the whole construct, `@name` on its name, `@doc` on its
documentation.

```lisp
(dolist (tag (ts:tree-tags (ts:load-query "python" "tags") tree))
  (format t "~A ~A ~:[use~;definition~] ~A~%"
          (ts:tag-name tag) (ts:tag-kind tag) (ts:tag-definition-p tag)
          (ts:tag-line tag)))
```

- `#strip!` and `#select-adjacent!` are applied to the documentation.
- There is one tag per name: a definition wins over a use.
- A pattern that says `(#is-not? local)` makes no tag for local names. What
  is local comes from `:locals`, a locals query, or from scopes and
  definitions marked in the tags query itself.

## Folds and indentation

`tree-folds` returns the stretches of lines that a *folds query* marks with
`@fold`, outermost first, one for each set of lines:

```lisp
(ts:tree-folds (ts:make-query "python" "[(function_definition) (class_definition)] @fold")
               tree)
;; => (#<FOLD class_definition, rows 1 to 7> #<FOLD function_definition, rows 2 to 6>)
```

`tree-indents` returns the indentation of every line by an *indents query*
in the manner of nvim-treesitter, whose rules it follows: `@indent.begin`,
`@indent.branch`, `@indent.dedent`, `@indent.end`, `@indent.zero`,
`@indent.ignore`, `@indent.auto` and `@indent.align`, with
`(#set! indent.immediate)` and `(#set! indent.start_at_same_line)`.
`line-indent` does one line.

```lisp
(defvar *indents* (ts:make-query "python" "
   [(function_definition) (if_statement)] @indent.begin
   ((argument_list) @indent.align
     (#set! indent.open_delimiter \"(\") (#set! indent.close_delimiter \")\"))
   [\")\" (else_clause)] @indent.branch"))

(ts:tree-indents *indents* tree :width 4)   ; => (0 4 8 10 4 ...)  columns
(ts:tree-indents *indents* tree)            ; => (0 1 2 (:column 10) 1 ...)  levels
```

- With `:width`, the columns in one level, each entry is the column the
  line should start in.
- Without it each entry is a count of levels, or `(:column N)` for a line
  that an `@indent.align` node lines up with its opening delimiter.
- `nil` either way is a line to leave alone.

An `@indent.align` node lines its inner lines up with what follows its
opening delimiter, or indents them one level if the delimiter ends its line.
Its pattern names the delimiters with `indent.open_delimiter` and
`indent.close_delimiter`, and may set `indent.increment` and
`indent.avoid_last_matching_next`; the last of these needs `:width`. Columns
count bytes (code units in UTF-16), with a tab as one.

Text in another language is indented by that language's own query when
you pass the injected trees and a function that finds the queries:

```lisp
(ts:tree-indents *indents* tree
                 :width 4
                 :injected (ts:injected-trees *injections* tree)
                 :queries (lambda (language) (find-indents-query language)))
```

A line that starts inside an injected tree is indented by its query, from
the column of the line the injected text starts on (without `:width`, from
the level that line has).

In a folds query `(#trim! @fold)` leaves the blank lines at the end of a
node out of the fold, and `(#offset! @fold ...)` moves its ends.

Grammars rarely ship these two kinds of query; editors keep their own.
`(ts:load-query language "folds")` reads `folds.scm` from the query
directories if you have one.

## Text objects

`tree-text-objects` returns the parts of a document that a *text objects
query* names, by the convention of nvim-treesitter-textobjects:
`@function.outer`, `@function.inner`, `@parameter.inner` and so on. The
names are the query's own.

```lisp
(defvar *objects* (ts:make-query "python" "
   (function_definition body: (block) @function.inner) @function.outer
   (parameters (identifier) @parameter.inner)"))

(ts:tree-text-objects *objects* tree :name "function.outer")
(ts:text-object-at *objects* tree "function.outer" byte)      ; innermost around BYTE
(ts:next-text-object *objects* tree "parameter.inner" byte)   ; first that starts after
(ts:previous-text-object *objects* tree "function.outer" byte :edge :end)
```

- A `text-object` has `text-object-name`, start and end bytes and points,
  `text-object-range`, and `text-object-text`.
- Several nodes captured under one name in one match make one object from
  the first to the last, and so does `(#make-range! "name" @from @to)`.
- `(#offset! @name start-row start-column end-row end-column)` moves the
  ends of an object, and `(#trim! @name)` leaves the blank lines at its end
  out. `(#trim! @name 1 1 1 1)` also trims blank lines at the start and
  spaces at both ends; each `1` turns one of the four on.
- `text-object-node` is the node an object is, or `nil` for an object made
  of several nodes or moved by `#offset!`.
- `text-object-at` takes `:lookahead t` to return the next object when
  nothing is around the position.

## Injections

The highlighter follows injections by itself. For anything else that wants
the text in other languages, or its syntax trees:

```lisp
(defvar *injections* (ts:make-query "python" "
   ((call function: (identifier) @_f
          arguments: (argument_list (string (string_content) @injection.content)))
    (#eq? @_f \"ruby\")
    (#set! injection.language \"ruby\"))"))

(ts:tree-injections *injections* tree)
;; => (#<INJECTION ruby 6-12>)

(ts:parse-injection (first *) tree)      ; => a Ruby TREE, or NIL without the grammar
(ts:injected-trees *injections* tree)    ; => ((injection . tree) ...)
```

- An `injection` has `injection-language` (the name as the query gave it),
  `injection-ranges`, `injection-combined-p` and `injection-text`.
- The injected tree shares the document's text, and its positions are
  positions in the document.
- `parse-injection` takes `:language` to choose the grammar and `:old-tree`
  to reparse incrementally after an edit.
- `injected-trees` takes `:languages`, a function from a name to a language,
  and `:queries`, a function from a language to its own injections query;
  with the latter it follows injections inside injections, down to
  `*injection-depth-limit*` levels.
- The query conventions are tree-sitter's: `injection.language`,
  `injection.content`, `injection.self`, `injection.parent`,
  `injection.combined` and `injection.include-children`.
- Neovim's directives work too: `#offset!` and `#trim!` on
  `@injection.content`, and `#gsub!` and `#downcase!` on
  `@injection.language`, for a name that has to be worked out of the text.
  The highlighter honours them as well.

## Characters and bytes

Positions in this library are bytes of the encoded text. These convert, for
any encoding the tree can have:

```lisp
(ts:character-byte-offset "a→b" 2)          ; => 4
(ts:byte-character-offset "a→b" 4)          ; => 2
(ts:character-point string index)           ; => a point, for an edit
(ts:node-character-range node)              ; => start and end, for subseq
(ts:make-string-edit old new start old-end new-end)   ; => an input-edit
```

`make-string-edit` is the usual way to tell a tree about a change made to a
Lisp string. Each function reads the text up to the position, so convert
many positions in one pass of your own if the text is large.

## Threads

- **Shared freely:** languages, queries, highlighters, and the registries
  behind `load-language`, `find-highlighter`, `define-predicate` and
  `define-property`.
- **One thread at a time:** a parser, a cursor, a query cursor, a lookahead
  iterator and a tree, including the nodes of that tree. This is
  tree-sitter's own rule. To use a tree in another thread give it
  `(ts:tree-copy tree)`, which is cheap; a copy starts without the remembered
  highlighting state.
- `free` may be called on the same object from several threads.
- Callbacks (`parse-input` readers, progress functions, loggers, decoders)
  run in the thread that made the call.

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

    $ bin/cl-tree-sitter tags hello.py
    greet  function  def  [2, 4] - [2, 9]  def greet(name, punctuation="!"):
    print  call      ref  [4, 4] - [4, 9]  print("Hello, " + name + punctuation)

| Command | What it prints | Query file it reads |
|---------|----------------|---------------------|
| `parse` | The syntax tree; `--sexp`, `--dot` or `--text` change its form | none |
| `query` | The captures of a query given with `-q` or `-f` | none |
| `highlight` | The file coloured for a terminal; `--html`, `--standalone`, `--theme` | `highlights.scm` |
| `tags` | The names the file defines and uses | `tags.scm` |
| `locals` | Local definitions, and what each reference refers to | `locals.scm` |
| `folds` | The rows that can be folded | `folds.scm` |
| `indents` | Each line with the indentation it should have; `-w N` for columns | `indents.scm` |
| `objects` | Text objects; `-n NAME` for one kind | `textobjects.scm` |
| `injections` | The text that is in another language | `injections.scm` |
| `languages` | The grammars that can be loaded | none |

    $ bin/cl-tree-sitter folds -Q ~/queries a.py b.py     # several files
    $ bin/cl-tree-sitter indents -w 4 -f my-indents.scm a.py
    $ bin/cl-tree-sitter objects -n function.outer --json a.py
    $ bin/cl-tree-sitter parse --dot a.py | dot -Tsvg > a.svg
    $ bin/cl-tree-sitter parse -e utf-16le windows.py
    $ echo 'puts 1' | bin/cl-tree-sitter parse --language ruby --sexp -

- **Language.** It comes from the file extension unless `--language` is
  given, which then applies to every file.
- **Queries.** A command reads its query file for the language from the
  query directories; `-Q DIR` adds one, expecting `DIR/LANGUAGE/KIND.scm`.
  `-q PATTERN` or `-f FILE` gives the query directly.
- **Several files.** Each file's output follows a line `==> FILE <==`. A
  file that cannot be read or parsed is reported and the rest are still
  done.
- **JSON.** `--json` writes one object per file, each on its own line, with
  the file's name under `"file"`. Rows, columns and byte offsets count from
  zero, and text outside ASCII is written as `\u` escapes.
- **Encoding.** `-e` takes `utf-8` (the default), `utf-16le` or `utf-16be`.
- **Exit status.** 0 on success, 1 when `parse` found syntax errors (listed
  on standard error), 2 when something else went wrong; with several files,
  the worst of them.

## License

MIT; see [LICENSE](LICENSE).
