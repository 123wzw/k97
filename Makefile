.PHONY: build clean test install

DUNE := dune

build:
	$(DUNE) build

clean:
	$(DUNE) clean

test:
	$(DUNE) runtest

install:
	$(DUNE) install

example-basic: build
	$(DUNE) exec numlc -- -f examples/basic.numl -o examples/basic.ll --print-ir

example-matrix: build
	$(DUNE) exec numlc -- -f examples/matrix.numl -o examples/matrix.ll --print-ir

example-linalg: build
	$(DUNE) exec numlc -- -f examples/linalg.numl -o examples/linalg.ll --print-ir

example-taylor: build
	$(DUNE) exec numlc -- -f examples/taylor.numl -o examples/taylor.ll --print-ir

example-heat: build
	$(DUNE) exec numlc -- -f examples/heat_sim.numl -o examples/heat_sim.ll --print-ir

native-basic: build
	$(DUNE) exec numlc -- -f examples/basic.numl -O2 -c -o examples/basic

compile-ir:
	llc -relocation-model=pic $(FILE).ll -o $(FILE).s
	gcc -c $(FILE).s -o $(FILE).o
	gcc -c stdlib/numl_runtime.c -o stdlib/numl_runtime.o -O2
	gcc $(FILE).o stdlib/numl_runtime.o -o $(FILE) -lm
