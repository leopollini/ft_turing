OPAM ?= opam
OCAMLC ?= $(OPAM) exec -- ocamlc
YOJSON_DIR ?= $(shell $(OPAM) var lib 2>/dev/null)/yojson
BUILD_DIR := build
PROGRAM := ft_turing
SOURCES := types.ml stats.ml deepthought.ml main.ml
OBJECTS := $(patsubst %.ml,$(BUILD_DIR)/%.cmo,$(SOURCES))

.PHONY: all clean re

all: $(PROGRAM)

$(BUILD_DIR):
	mkdir -p $@

$(BUILD_DIR)/%.cmo: %.ml | $(BUILD_DIR)
	cd $(BUILD_DIR) && $(OCAMLC) -I . -I $(YOJSON_DIR) -c -o $*.cmo ../$<

$(BUILD_DIR)/stats.cmo: $(BUILD_DIR)/types.cmo
$(BUILD_DIR)/main.cmo: $(BUILD_DIR)/types.cmo $(BUILD_DIR)/stats.cmo $(BUILD_DIR)/deepthought.cmo

$(PROGRAM): $(OBJECTS)
	$(OCAMLC) -I $(BUILD_DIR) -I $(YOJSON_DIR) $(YOJSON_DIR)/yojson.cma $(OBJECTS) -o $@

re: clean all

clean:
	rm -rf $(BUILD_DIR)