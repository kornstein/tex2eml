# tex2eml -- no external dependency, plain ocamlopt.
#
# The build is intentionally a small ordered loop rather than a
# dependency-aware build system: the project must compile with nothing
# but the OCaml compiler, and the module order below is the dependency
# order.

OCAMLOPT ?= ocamlopt
OCAMLFLAGS ?= -w +a-4-9-40-41-42-44-45-70
BUILD := _build

MODULES := rat cnum ast eml latex_lexer latex_parser rules compile eval \
           eml_parse decompile verify search extract cli main

SOURCES := $(addprefix src/,$(addsuffix .ml,$(MODULES)))
OBJS := $(addprefix $(BUILD)/,$(addsuffix .cmx,$(MODULES)))

.PHONY: all clean test check figure

all: tex2eml

$(BUILD):
	@mkdir -p $(BUILD)

$(BUILD)/.built: $(SOURCES) | $(BUILD)
	@for m in $(MODULES); do \
	  $(OCAMLOPT) $(OCAMLFLAGS) -I $(BUILD) -c -o $(BUILD)/$$m.cmx src/$$m.ml || exit 1; \
	done
	@touch $@

tex2eml: $(BUILD)/.built
	$(OCAMLOPT) -I $(BUILD) -o $@ $(OBJS)

$(BUILD)/runner.cmx: test/runner.ml $(BUILD)/.built
	$(OCAMLOPT) $(OCAMLFLAGS) -I $(BUILD) -c -o $@ test/runner.ml

test_runner: $(BUILD)/runner.cmx
	$(OCAMLOPT) -I $(BUILD) -o $@ $(filter-out $(BUILD)/main.cmx,$(OBJS)) $(BUILD)/runner.cmx

test: test_runner
	./test_runner

check: test

# The functional diagram is documentation: tectonic and pdftoppm are
# only needed here, never to build or test the compiler.  The PDF is a
# build product and is not versioned; the PNG is the rendering used by
# the README and is versioned.
FIGURE := docs/figures/pipeline.pdf
FIGURE_PNG := docs/figures/pipeline.png

figure: $(FIGURE) $(FIGURE_PNG)

$(FIGURE): docs/figures/pipeline.tex
	tectonic $<

$(FIGURE_PNG): $(FIGURE)
	pdftoppm -png -r 200 -singlefile $< $(basename $@)

clean:
	rm -rf $(BUILD) tex2eml test_runner
