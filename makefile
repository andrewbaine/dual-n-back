
DUNE := opam exec -- dune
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
	opam install . --deps-only --with-dev-setup --with-test

.PHONY: watch
watch:
	$(DUNE) build @react --watch
