
# Use the local opam switch (_opam) of this checkout if present, otherwise
# the one in the main checkout (so git worktrees share it). Override with
# `make OPAM_SWITCH=<name-or-dir>`.
OPAM_SWITCH ?= $(if $(wildcard $(CURDIR)/_opam),$(CURDIR),$(abspath $(dir $(shell git rev-parse --path-format=absolute --git-common-dir))))
OPAM := opam
OPAM_EXEC := $(OPAM) exec --switch=$(OPAM_SWITCH) --set-switch --
DUNE := $(OPAM_EXEC) dune
REACT_APP := _build/default/src/output/src/ReactApp.js

SRC := src/dune lib/dune $(wildcard src/*.ml) $(wildcard src/*.re) $(wildcard lib/*.ml) $(wildcard lib/*.re) src/app.css

$(REACT_APP): $(SRC)
	$(DUNE) build @react

.PHONY: build
build: $(REACT_APP)

.PHONY: serve
serve: $(REACT_APP)
	npx webpack serve --open --mode development --entry ./$(REACT_APP)

.PHONY: bundle
bundle: $(REACT_APP)
	npx webpack

dual_n_back.opam: dune-project
	$(DUNE) build $@

.PHONY: deps
deps:	dual_n_back.opam
	$(OPAM) install --switch=$(OPAM_SWITCH) . --deps-only --with-dev-setup --with-test

.PHONY: watch
watch:
	$(DUNE) build @react --watch

.PHONY: clean
clean:
	$(DUNE) clean
	rm -rf dist
