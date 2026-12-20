# ghcup puts its tools in a directory that is often not on the PATH.
export PATH := $(HOME)/.ghcup/bin:$(PATH)

# Debian and Ubuntu without libgmp-dev have the gmp runtime library but
# not the link name GHC asks for. On such a host one is made here.
GMP := /usr/lib/x86_64-linux-gnu/libgmp.so.10
SHIM := $(if $(wildcard $(GMP)),.toolchain/lib/libgmp.so)
export LIBRARY_PATH := $(CURDIR)/.toolchain/lib$(if $(LIBRARY_PATH),:$(LIBRARY_PATH))

.PHONY: build test test-js examples site

build: $(SHIM)
	cabal build all

test: $(SHIM)
	cabal test --test-show-details=failures

# Verify bit-for-bit parity between the browser JS core and tx0-audio.
test-js: build
	bin=$$(cabal list-bin tx0-audio) && node scripts/verify-js-parity.mjs "$$bin"

# Each example program as a sound file, driven from examples/manifest.json.
examples: build
	bin=$$(cabal list-bin tx0-audio) && python3 -c 'import json; [print(t["file"], t["seconds"], t["id"]) for t in json.load(open("examples/manifest.json"))]' | while read -r file secs id; do \
	  $$bin program "examples/$$file" --seconds "$$secs" --out "$$id.wav" || exit 1; \
	done

# Static console, JS TX-0 core, examples, and pre-rendered WAVs for GitHub Pages.
site: examples
	rm -rf _site
	mkdir -p _site/audio _site/examples _site/js
	cp site/index.html site/style.css _site/
	cp site/js/*.js _site/js/
	cp examples/manifest.json examples/*.tx0 _site/examples/
	python3 -c 'import json, shutil; [shutil.copyfile(t["id"] + ".wav", "_site/audio/" + t["id"] + ".wav") for t in json.load(open("examples/manifest.json"))]'

$(SHIM):
	mkdir -p $(dir $@)
	ln -sf $(GMP) $@

# Break each rule on purpose and see its test fail. About ten minutes.
.PHONY: mutants
mutants: $(SHIM)
	python3 scripts/mutants.py
