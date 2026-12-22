NO=OPAMROOTISOK=1 opam exec -- dune exec no --

all: build

build:
	@opam exec -- dune build
clean:
	opam exec -- dune clean
run:
	@$(NO) compile wtf.no

bin:
	@$(NO) wtf.no | qbe - | cc -no-pie -x assembler -

.PHONY: test clean run
