OCAMLC ?= ocamlc
FLAGS = -I +unix -I src/ara334
LIBS = unix.cma

SRC_LIB = src/ara334/json.ml src/ara334/proposicional.ml \
      src/ara334/primeira_ordem.ml src/ara334/deducao.ml \
      src/ara334/demo.ml src/ara334/web.ml
SRC = $(SRC_LIB) src/main.ml
BIN = ara334-bin

test: build
	$(OCAMLC) $(FLAGS) $(LIBS) $(SRC_LIB) tests/test_ara334.ml -o test_ara334
	./test_ara334

build:
	$(OCAMLC) $(FLAGS) $(LIBS) $(SRC) -o $(BIN)

demo: build
	./$(BIN) demo

version: build
	./$(BIN) --version

assets: build
	$(OCAMLC) -I src/ara334 src/ara334/proposicional.ml tools/gerar_svg.ml -o ara334-gerar-svg
	./ara334-gerar-svg
	rm -f ara334-gerar-svg
	python3 tools/make_gifs.py

clean:
	rm -f $(BIN) test_ara334 ara334-gerar-svg
	rm -f src/ara334/*.cmi src/ara334/*.cmo src/ara334/*.cmx src/ara334/*.o
	rm -f src/*.cmi src/*.cmo src/*.cmx src/*.o
	rm -f tests/*.cmi tests/*.cmo tests/*.cmx tests/*.o
	rm -f tools/*.cmi tools/*.cmo tools/*.cmx tools/*.o

.PHONY: test build demo version assets clean
