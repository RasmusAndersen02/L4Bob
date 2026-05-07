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

.PHONY: all core tests clean

all: core tests

core:
	$(MOSMLC) -c $(INCLUDES) L4utils.sig L4utils.sml
	$(MOSMLC) -c $(INCLUDES) L4cfg.sig L4cfg.sml
	$(MOSMLC) -c $(INCLUDES) L4liveness.sig L4liveness.sml
	$(MOSMLC) -c $(INCLUDES) L4interference.sig L4interference.sml
	$(MOSMLC) -c $(INCLUDES) L4regalloc.sig L4regalloc.sml

tests: $(TEST_BINS)

tests/%: tests/%.sml core
	$(MOSMLC) -o "$@" $(INCLUDES) "$<"

clean:
	rm -f *.ui *.uo a.out
	rm -f tests/*.ui tests/*.uo
	rm -f $(TEST_BINS)
