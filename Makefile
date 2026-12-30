# commode: the usual tasks, by dune (see README.md).
#
# Copyright (c) 2020, Frédéric Bour. BSD 3-clause license: see LICENSE.

.PHONY: all test check-targets install clean

all:
	dune build

# The binaries in PREFIX/bin, the runtime of retcon in
# PREFIX/share/commode/runtime (without opam: opam pin add . does it)
PREFIX ?= /usr/local
install:
	dune build @install
	dune install --prefix $(PREFIX)

test:
	dune runtest

# Compare the target models of the elaborator with clang (needs clang)
check-targets: all
	python3 tests/typer/check_targets.py

clean:
	dune clean
