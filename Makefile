.PHONY: build test clean dev check-erlang extract

build:
	dune build

test:
	dune runtest

clean:
	dune clean

dev:
	dune build @check --watch

# Compile Erlang runtime modules
check-erlang:
	@mkdir -p _build/erl
	@for f in runtime/src/*.erl; do \
		echo "Compiling $$f..."; \
		erlc -o _build/erl "$$f"; \
	done
	@echo "All Erlang modules compiled successfully."

# F* extraction (requires fstar.exe in PATH)
# Extracts .fst source to OCaml, placing output in lib/
# TODO: wire this up when F* verification is ready
extract:
	@echo "F* extraction not yet wired up."
	@echo "F* source files are in src/"
	@echo "Hand-written OCaml equivalents are in lib/"
	@echo "When ready, this will run:"
	@echo "  fstar.exe --codegen OCaml --odir lib/ src/*.fst"

fmt:
	dune fmt 2>/dev/null || ocamlformat --inplace lib/*.ml bin/*.ml test/*.ml
