# ASDF is required explicitly so that this works without a Lisp init file.
LISP ?= sbcl --non-interactive --eval '(require "asdf")'

.PHONY: all build test deps clean

all: build

# Fetch the Lisp dependencies listed in ocicl.csv into ./ocicl/.
deps:
	ocicl install

# Build the bin/cl-tree-sitter executable (ASDF program-op).
build:
	$(LISP) --eval '(asdf:make "tree-sitter/cli")'

test:
	$(LISP) --eval '(asdf:test-system "tree-sitter")'

clean:
	rm -rf bin
