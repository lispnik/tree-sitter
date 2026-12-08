;;;; package.lisp

(defpackage #:tree-sitter/ffi
  (:use #:cl)
  (:documentation "Raw CFFI declarations for the tree-sitter C API (api.h).
The C function ts_foo_bar is TS-FOO-BAR here.")
  (:export
   ;; library
   #:libtree-sitter #:*library-directories* #:library-directories #:free
   #:+language-version+ #:+min-compatible-language-version+
   ;; Lisp side value types
   #:point #:make-point #:point-p #:point-row #:point-column
   #:range #:make-range #:range-p
   #:range-start-point #:range-end-point #:range-start-byte #:range-end-byte
   #:input-edit #:make-input-edit #:input-edit-p
   #:input-edit-start-byte #:input-edit-old-end-byte #:input-edit-new-end-byte
   #:input-edit-start-point #:input-edit-old-end-point
   #:input-edit-new-end-point
   #:node #:node-p #:node-id #:node-tree-address #:node-owner
   #:read-point #:write-point #:read-node #:write-node
   #:read-range #:write-range #:write-input-edit
   ;; foreign types
   #:ts-point #:ts-range #:ts-node #:ts-input-edit #:ts-tree-cursor
   #:ts-query-capture #:ts-query-match #:ts-query-predicate-step
   #:ts-language-metadata #:ts-input #:ts-parse-options #:ts-parse-state
   #:input-encoding #:symbol-type #:quantifier #:query-error
   #:predicate-step-type
   #:ts-query-cursor-options #:ts-query-cursor-state #:ts-logger #:log-type
   ;; C functions
   #:ts-query-cursor-exec-with-options #:ts-parser-set-logger
   #:ts-point-edit #:ts-range-edit #:ts-query-copy #:ts-language-is-parseable
   #:ts-query-cursor-set-containing-byte-range
   #:ts-query-cursor-set-containing-point-range
   #:ts-parser-parse-with-options #:ts-lookahead-iterator-reset
   #:ts-lookahead-iterator-language
   #:ts-parser-new #:ts-parser-delete #:ts-parser-language
   #:ts-parser-set-language #:ts-parser-set-included-ranges
   #:ts-parser-included-ranges #:ts-parser-parse-string
   #:ts-parser-parse-string-encoding #:ts-parser-reset
   #:ts-parser-print-dot-graphs #:ts-tree-copy #:ts-tree-delete
   #:ts-tree-root-node #:ts-tree-root-node-with-offset #:ts-tree-language
   #:ts-tree-included-ranges #:ts-tree-edit #:ts-tree-get-changed-ranges
   #:ts-tree-print-dot-graph #:ts-node-type #:ts-node-symbol
   #:ts-node-language #:ts-node-grammar-type #:ts-node-grammar-symbol
   #:ts-node-start-byte #:ts-node-start-point #:ts-node-end-byte
   #:ts-node-end-point #:ts-node-string #:ts-node-is-null #:ts-node-is-named
   #:ts-node-is-missing #:ts-node-is-extra #:ts-node-has-changes
   #:ts-node-has-error #:ts-node-is-error #:ts-node-parse-state
   #:ts-node-next-parse-state #:ts-node-parent
   #:ts-node-child-with-descendant #:ts-node-child
   #:ts-node-field-name-for-child #:ts-node-field-name-for-named-child
   #:ts-node-child-count #:ts-node-named-child #:ts-node-named-child-count
   #:ts-node-child-by-field-name #:ts-node-child-by-field-id
   #:ts-node-next-sibling #:ts-node-prev-sibling #:ts-node-next-named-sibling
   #:ts-node-prev-named-sibling #:ts-node-first-child-for-byte
   #:ts-node-first-named-child-for-byte #:ts-node-descendant-count
   #:ts-node-descendant-for-byte-range #:ts-node-descendant-for-point-range
   #:ts-node-named-descendant-for-byte-range
   #:ts-node-named-descendant-for-point-range #:ts-node-edit #:ts-node-eq
   #:ts-tree-cursor-new #:ts-tree-cursor-delete #:ts-tree-cursor-reset
   #:ts-tree-cursor-reset-to #:ts-tree-cursor-current-node
   #:ts-tree-cursor-current-field-name #:ts-tree-cursor-current-field-id
   #:ts-tree-cursor-goto-parent #:ts-tree-cursor-goto-next-sibling
   #:ts-tree-cursor-goto-previous-sibling #:ts-tree-cursor-goto-first-child
   #:ts-tree-cursor-goto-last-child #:ts-tree-cursor-goto-descendant
   #:ts-tree-cursor-current-descendant-index #:ts-tree-cursor-current-depth
   #:ts-tree-cursor-goto-first-child-for-byte
   #:ts-tree-cursor-goto-first-child-for-point #:ts-tree-cursor-copy
   #:ts-query-new #:ts-query-delete #:ts-query-pattern-count
   #:ts-query-capture-count #:ts-query-string-count
   #:ts-query-start-byte-for-pattern #:ts-query-end-byte-for-pattern
   #:ts-query-predicates-for-pattern #:ts-query-is-pattern-rooted
   #:ts-query-is-pattern-non-local #:ts-query-is-pattern-guaranteed-at-step
   #:ts-query-capture-name-for-id #:ts-query-capture-quantifier-for-id
   #:ts-query-string-value-for-id #:ts-query-disable-capture
   #:ts-query-disable-pattern #:ts-query-cursor-new #:ts-query-cursor-delete
   #:ts-query-cursor-exec #:ts-query-cursor-did-exceed-match-limit
   #:ts-query-cursor-match-limit #:ts-query-cursor-set-match-limit
   #:ts-query-cursor-set-byte-range #:ts-query-cursor-set-point-range
   #:ts-query-cursor-next-match #:ts-query-cursor-remove-match
   #:ts-query-cursor-next-capture #:ts-query-cursor-set-max-start-depth
   #:ts-language-copy #:ts-language-delete #:ts-language-symbol-count
   #:ts-language-state-count #:ts-language-symbol-for-name
   #:ts-language-field-count #:ts-language-field-name-for-id
   #:ts-language-field-id-for-name #:ts-language-supertypes
   #:ts-language-subtypes #:ts-language-symbol-name #:ts-language-symbol-type
   #:ts-language-abi-version #:ts-language-metadata #:ts-language-next-state
   #:ts-language-name #:ts-lookahead-iterator-new
   #:ts-lookahead-iterator-delete #:ts-lookahead-iterator-reset-state
   #:ts-lookahead-iterator-next #:ts-lookahead-iterator-current-symbol
   #:ts-lookahead-iterator-current-symbol-name))

(defpackage #:tree-sitter
  (:nicknames #:ts)
  (:use #:cl)
  (:local-nicknames (#:ffi #:tree-sitter/ffi))
  (:import-from #:tree-sitter/ffi
                #:point #:make-point #:point-p #:point-row #:point-column
                #:range #:make-range #:range-p
                #:range-start-point #:range-end-point
                #:range-start-byte #:range-end-byte
                #:input-edit #:make-input-edit #:input-edit-p
                #:input-edit-start-byte #:input-edit-old-end-byte
                #:input-edit-new-end-byte #:input-edit-start-point
                #:input-edit-old-end-point #:input-edit-new-end-point
                #:node #:node-p
                #:+language-version+ #:+min-compatible-language-version+)
  (:documentation "High level Common Lisp interface to tree-sitter.")
  (:export
   ;; conditions
   #:tree-sitter-error #:language-error #:language-not-found
   #:language-version-mismatch #:parse-failure #:missing-source #:query-syntax-error
   #:query-error-kind #:query-error-offset #:query-error-source
   #:use-after-free
   ;; points & ranges
   #:point #:make-point #:point-p #:point-row #:point-column
   #:range #:make-range #:range-p
   #:range-start-point #:range-end-point #:range-start-byte #:range-end-byte
   ;; languages
   #:language #:load-language #:ensure-language #:available-languages
   #:*library-directories* #:language-name #:language-abi-version
   #:language-version #:language-symbol-count #:language-state-count
   #:language-field-count #:language-symbol-name #:language-symbol-id
   #:language-symbol-type #:language-field-name #:language-field-id
   #:language-supertypes #:language-subtypes #:language-next-state
   #:language-copy #:language-parseable-p
   ;; lookahead
   #:lookahead-iterator #:make-lookahead-iterator #:lookahead-iterator-next
   #:lookahead-iterator-symbol #:lookahead-iterator-symbol-name
   #:lookahead-iterator-reset #:lookahead-iterator-language
   #:lookahead-symbol-names #:invalid-parse-state
   #:+language-version+ #:+min-compatible-language-version+
   ;; parser
   #:parser #:make-parser #:parser-language #:parser-included-ranges
   #:parser-reset #:parser-logger #:parser-print-dot-graphs #:parse-string #:parse-octets #:parse-file #:parse-input
   ;; tree
   #:tree #:tree-root-node #:tree-language #:tree-source #:tree-encoding
   #:tree-copy #:tree-root-node-with-offset #:tree-dot-graph
   #:tree-edit #:tree-changed-ranges #:tree-included-ranges
   #:input-edit #:make-input-edit #:input-edit-p
   #:input-edit-start-byte #:input-edit-old-end-byte #:input-edit-new-end-byte
   #:input-edit-start-point #:input-edit-old-end-point
   #:input-edit-new-end-point #:byte-offset-point #:point-edit #:range-edit
   ;; resource management
   #:free #:with-freeing
   ;; node
   #:node #:node-p #:node-tree #:node-type #:node-symbol #:node-grammar-type
   #:node-grammar-symbol #:node-language
   #:node-start-byte #:node-end-byte #:node-start-point #:node-end-point
   #:node-range #:node-text #:node-sexp #:node-string
   #:node-named-p #:node-missing-p #:node-extra-p #:node-error-p
   #:node-has-error-p #:node-has-changes-p
   #:node-parse-state #:node-next-parse-state
   #:node-parent #:node-child #:node-named-child #:node-child-count
   #:node-named-child-count #:node-children #:node-named-children
   #:node-child-by-field-name #:node-child-by-field-id
   #:node-field-name-for-child #:node-field-name-for-named-child
   #:node-child-with-descendant
   #:node-next-sibling #:node-prev-sibling
   #:node-next-named-sibling #:node-prev-named-sibling
   #:node-first-child-for-byte #:node-first-named-child-for-byte
   #:node-descendant-count
   #:node-descendant-for-byte-range #:node-descendant-for-point-range
   #:node-named-descendant-for-byte-range
   #:node-named-descendant-for-point-range
   #:node-eq #:node-edit #:do-children #:map-tree #:do-tree
   ;; tree cursor
   #:cursor #:make-cursor #:cursor-node #:cursor-field-name #:cursor-field-id
   #:cursor-goto-parent #:cursor-goto-next-sibling
   #:cursor-goto-previous-sibling #:cursor-goto-first-child
   #:cursor-goto-last-child #:cursor-goto-descendant
   #:cursor-goto-first-child-for-byte #:cursor-goto-first-child-for-point
   #:cursor-descendant-index #:cursor-depth #:cursor-reset #:cursor-reset-to
   #:cursor-copy
   ;; queries
   #:query #:make-query #:query-copy #:query-source #:query-language #:query-pattern-count
   #:query-capture-count
   #:query-string-count #:query-capture-names #:query-capture-name
   #:query-capture-quantifier #:query-predicates
   #:query-property-settings #:query-property-predicates
   #:query-property #:query-property-p #:property-key #:property-value
   #:property-capture #:property-negated
   #:query-pattern-start-byte #:query-pattern-end-byte
   #:query-pattern-rooted-p #:query-pattern-non-local-p
   #:query-pattern-guaranteed-at-step-p
   #:query-disable-capture #:query-disable-pattern
   #:query-cursor #:make-query-cursor #:query-cursor-exec #:query-cursor-query
   #:query-cursor-next-match #:query-cursor-next-capture
   #:query-cursor-remove-match #:query-cursor-match-limit
   #:query-cursor-exceeded-match-limit-p #:query-cursor-cancelled-p
   #:query-match #:query-match-p #:match-id #:match-pattern-index #:match-captures
   #:match-capture #:match-capture-all
   #:capture #:capture-name #:capture-node #:capture-index
   #:query-matches #:query-captures #:do-query-matches
   #:*predicate-handlers* #:define-predicate
   #:*property-handlers* #:define-property
   ;; locals
   #:locals #:analyze-locals #:*locals* #:locals-tree #:locals-root-scope
   #:locals-scopes #:locals-definitions #:locals-references
   #:local-scope #:local-scope-p #:scope-node #:scope-parent #:scope-inherits-p
   #:scope-definitions
   #:local-definition #:local-definition-p #:definition-name #:definition-node
   #:definition-kind #:definition-value-node #:definition-scope
   #:definition-hoisted-p
   #:definition-references
   #:local-reference #:local-reference-p #:reference-name #:reference-node
   #:reference-scope #:reference-definition
   #:node-local-definition #:node-local-reference #:node-local-p
   #:node-local-scope
   ;; highlighting
   #:highlighter #:make-highlighter #:load-highlighter #:find-highlighter
   #:register-highlighter #:highlighter-not-found #:*query-directories*
   #:highlighter-language #:highlighter-highlights #:highlighter-locals
   #:highlighter-injections #:highlighter-hoist
   #:highlight-tree #:highlight-string #:update-highlights
   #:map-highlighted-text
   #:highlight-span #:highlight-span-p #:span-start-byte #:span-end-byte
   #:span-name #:span-language
   #:write-highlighted-ansi #:write-highlighted-html #:*ansi-theme*
   #:*ansi-theme-256* #:*html-theme* #:*html-theme-dark*
   #:write-highlight-stylesheet
   #:*injection-depth-limit* #:query-file-not-found-directories
   ;; tags
   #:tree-tags #:load-query #:query-file-not-found
   #:query-file-not-found-name #:query-file-not-found-file
   ;; folds and indentation
   #:tree-folds #:fold #:fold-p #:fold-start-row #:fold-end-row #:fold-node
   #:tree-indents #:line-indent
   ;; text objects
   #:tree-text-objects #:text-object-at #:next-text-object
   #:previous-text-object #:text-object #:text-object-p #:text-object-name
   #:text-object-start-byte #:text-object-end-byte #:text-object-start-point
   #:text-object-end-point #:text-object-node #:text-object-range
   #:text-object-text
   ;; injections
   #:tree-injections #:parse-injection #:injected-trees #:injection
   #:injection-p #:injection-language #:injection-ranges
   #:injection-combined-p #:injection-start-byte #:injection-end-byte
   #:injection-text
   #:tag #:tag-p #:tag-name #:tag-kind #:tag-definition-p #:tag-node
   #:tag-name-node #:tag-line #:tag-docs
   ;; characters and bytes
   #:character-byte-offset #:byte-character-offset #:character-point
   #:make-string-edit #:node-character-range))
