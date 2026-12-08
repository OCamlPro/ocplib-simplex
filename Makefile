
build:
	@dune build @all @install

doc:
	@dune build @doc

all: build doc

clean:
	@dune clean

test: build
	@dune runtest --no-buffer -f

lock:
	dune build ./ocplib-simplex.opam
	opam lock ./ocplib-simplex.opam -w
	# Remove OCaml compiler constraints
	sed -i '/"ocaml"\|"ocaml-base-compiler"\|"ocaml-system"\|"ocaml-config"/d' ./ocplib-simplex.opam.locked

WATCH?= @all
watch:
	@dune build $(WATCH) -w

install: build
	@dune install

uninstall:
	@dune uninstall

fmt:
	dune fmt

opam-deps:
	opam install . --deps-only

.PHONY: build doc all clean test lock watch install uninstall fmt opam-deps
