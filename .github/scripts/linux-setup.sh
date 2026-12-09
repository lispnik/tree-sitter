#!/bin/sh
# Prepare a Debian 13 machine to build and test the bindings.  Run as root.
#
# Debian's tree-sitter is older than the bindings need, so the library and
# the grammars the tests use are built from source into /usr/local.
set -eux

TREE_SITTER_VERSION=${TREE_SITTER_VERSION:-0.27.2}
PYTHON_GRAMMAR_VERSION=${PYTHON_GRAMMAR_VERSION:-0.25.0}
RUBY_GRAMMAR_VERSION=${RUBY_GRAMMAR_VERSION:-0.23.1}
OCICL_VERSION=${OCICL_VERSION:-2.21.0}
OCICL_SHA256=${OCICL_SHA256:-396a900748b9c9cfa568df81bb464f2b821b14f10211a4e3156ae79f780584ed}

export DEBIAN_FRONTEND=noninteractive
apt-get update -q
apt-get install -y -q --no-install-recommends \
        sbcl build-essential libffi-dev pkg-config curl ca-certificates make git

work=$(mktemp -d)
cd "$work"

fetch() {                       # fetch REPOSITORY VERSION
    curl -sfL "https://github.com/tree-sitter/$1/archive/refs/tags/v$2.tar.gz" | tar xz
    make -C "$1-$2" -j"$(nproc)"
    make -C "$1-$2" install PREFIX=/usr/local
}
fetch tree-sitter "$TREE_SITTER_VERSION"
fetch tree-sitter-python "$PYTHON_GRAMMAR_VERSION"
fetch tree-sitter-ruby "$RUBY_GRAMMAR_VERSION"
ldconfig

deb="ocicl_${OCICL_VERSION}-1_amd64.deb"
curl -sfLO "https://github.com/ocicl/ocicl/releases/download/v${OCICL_VERSION}/$deb"
echo "$OCICL_SHA256  $deb" | sha256sum -c -
apt-get install -y -q --no-install-recommends "./$deb"

cd /
rm -rf "$work"
sbcl --version
ocicl version
