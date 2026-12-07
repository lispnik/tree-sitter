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
| Trees     | `tree-root-node`, `tree-edit`, `tree-changed-ranges`, `tree-copy` |
| Nodes     | `node-type`, `node-text`, `node-child`, `node-parent`, `node-child-by-field-name`, `node-start-point`, `node-sexp`, `node-edit`, `do-children`, `do-tree`, … |
| Cursors   | `make-cursor`, `cursor-node`, `cursor-goto-first-child`, `cursor-goto-next-sibling`, … |
| Queries   | `make-query`, `query-matches`, `query-captures`, `do-query-matches`, `define-predicate` |
| Lookahead | `lookahead-symbol-names`, `make-lookahead-iterator`, `language-next-state` |

Every exported function has a docstring. The raw C API is available in the
package `tree-sitter/ffi`, where `ts_node_child` is `ts-node-child`.

Things to know:

- **Positions are bytes.** Offsets and columns count bytes of the UTF-8
  source, not characters. Use `node-text` rather than `subseq`.
- **Null nodes are `NIL`.** `node-parent` of the root, a missing child, and so
  on return `NIL`.
- **Memory.** Parsers, trees, cursors and queries are freed by the garbage
  collector, and a node keeps its tree alive. `ts:free` releases an object
  immediately and `ts:with-freeing` does so at the end of a scope; using a
  freed object signals `ts:use-after-free`.
- **Incremental parsing.** Call `tree-edit` with a `make-input-edit`, then
  parse the new text with `:old-tree`. `byte-offset-point` computes the points
  an edit needs, and `node-edit` brings a node you kept up to date.
- **Parsing a buffer.** `parse-input` takes a function instead of a string.
  It is called with a byte offset and the point there, and returns some text
  starting at that offset (a string or UTF-8 octets), or `NIL` at the end:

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
- **What was expected here?** `lookahead-symbol-names` lists the symbols valid
  in a parse state, e.g. `(node-parse-state error-node)`.
- **Predicates.** `#eq?`, `#match?`, `#any-of?` and their `not-`/`any-`
  variants are applied to matches. Regular expressions are CL-PPCRE's, which
  differ in small ways from the Rust syntax other tree-sitter hosts use.
  Other predicates (`#set!`, …) are ignored unless you add them with
  `define-predicate`; `query-predicates` returns them as data.

Not bound: UTF-16 input, query progress callbacks, the logger, WebAssembly
grammars and `ts_set_allocator`.

The read callback receives a `TSPoint` by value, which this binding takes as
one 64-bit integer. That matches the arm64 and x86-64 calling conventions;
`parse-input` is not expected to work on 32-bit or big-endian targets.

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

    $ echo 'puts 1' | bin/cl-tree-sitter parse --language ruby --sexp -
    $ bin/cl-tree-sitter languages
    $ bin/cl-tree-sitter help

The language comes from the file extension unless `--language` is given.
The exit status is 1 when the source has syntax errors (which are listed on
standard error) and 2 when something else went wrong.
