MOSMLC ?= mosmlc
INCLUDES := -I . -I ../frontend

TEST_SRCS := \
	tests/block_map_test.sml \
	tests/edge_args_test.sml \
	tests/liveness_detail_test.sml \
	tests/interference_test.sml \
	tests/interference_test.sml \
	tests/binarith_prefs_test.sml \
	tests/edge_args_test.sml \
	tests/regalloc_test.sml

TEST_BINS := $(TEST_SRCS:.sml=)

.PHONY: all core emit l4c tests clean

all: core emit l4c tests

core:
	$(MOSMLC) -c $(INCLUDES) L4utils.sig L4utils.sml
	$(MOSMLC) -c $(INCLUDES) L4cfg.sig L4cfg.sml
	$(MOSMLC) -c $(INCLUDES) L4liveness.sig L4liveness.sml
	$(MOSMLC) -c $(INCLUDES) L4interference.sig L4interference.sml
	$(MOSMLC) -c $(INCLUDES) L4regalloc.sig L4regalloc.sml
	$(MOSMLC) -c $(INCLUDES) L4backend.sml

emit: core
	$(MOSMLC) -c $(INCLUDES) L4emit.sig
	$(MOSMLC) -c $(INCLUDES) L4emit_core.sml
	$(MOSMLC) -c $(INCLUDES) L4emit_prim.sml
	$(MOSMLC) -c $(INCLUDES) L4emit_bounds.sml
	$(MOSMLC) -c $(INCLUDES) L4emit_call.sml
	$(MOSMLC) -c $(INCLUDES) L4pretty_printer.sml
	$(MOSMLC) -c $(INCLUDES) L4emit.sml

l4c: emit
	$(MOSMLC) -o L4c $(INCLUDES) L4c.sml

tests: $(TEST_BINS)

tests/%: tests/%.sml core
	$(MOSMLC) -o "$@" $(INCLUDES) "$<"

clean:
	rm -f *.ui *.uo a.out
	rm -f L4c
	rm -f tests/*.ui tests/*.uo
	rm -f $(TEST_BINS)
