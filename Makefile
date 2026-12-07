export GF
CABAL ?= cabal
PYTHON ?= python3
EXPORT_BUILD_DIR ?= dist-newstyle/export-check

.PHONY: browser-check build check content-check css-check export-check gf repl test

check: build test content-check

build: gf
	$(CABAL) build all

gf:
	bash scripts/build-gf.sh

content-check: gf
	$(CABAL) run palaver-content-check

browser-check: gf
	$(PYTHON) scripts/browser-check.py

css-check:
	$(PYTHON) scripts/check-css-usage.py

export-check:
	$(CABAL) build all --enable-tests --disable-optimization --enable-build-info --builddir="$(EXPORT_BUILD_DIR)" --ghc-options=-ddump-minimal-imports
	$(PYTHON) scripts/check-exports.py "$(EXPORT_BUILD_DIR)"

repl:
	$(CABAL) repl lib:palaver

test: gf css-check
	bash test/gf-relink.sh
	$(CABAL) test palaver-test --test-options=--no-create
	$(PYTHON) scripts/browser-check.py
