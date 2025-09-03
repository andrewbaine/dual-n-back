.PHONY: serve

DUNE := opam exec -- dune
REACT_APP := _build/default/src/output/src/ReactApp.js


.PHONY: 
$(REACT_APP):
	$(DUNE) build @react

serve: $(REACT_APP)
	npx webpack serve --open --mode development --entry ./$(REACT_APP)
