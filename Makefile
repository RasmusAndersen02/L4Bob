
BACKEND_DIR := compiler/backend
ASSEMBLER_DIR := assembler
EMULATOR_DIR := emulator

L4C := $(BACKEND_DIR)/L4c
ASSEMBLER_BIN := $(ASSEMBLER_DIR)/assembler
EMULATOR_BIN := $(EMULATOR_DIR)/emulator

all: compiler assembler emulator

compiler:
	$(MAKE) -C $(BACKEND_DIR) l4c

assembler:
	$(MAKE) -C $(ASSEMBLER_DIR)

emulator:
	$(MAKE) -C $(EMULATOR_DIR) emulator

pipeline: compiler assembler emulator
	@if [ -z "$(L4)" ]; then echo "Usage: make pipeline L4=L4progs/<name>.l4 ARGS=\"arg0 arg1 ...\""; exit 1; fi
	$(L4C) "$(L4)" $(ARGS)
	$(ASSEMBLER_BIN) "$(L4).basm" "$(basename $(L4)).out"
	$(EMULATOR_BIN) "$(basename $(L4)).out"

clean:
	$(MAKE) -C $(BACKEND_DIR) clean
	$(MAKE) -C $(ASSEMBLER_DIR) clean
	$(MAKE) -C $(EMULATOR_DIR) clean

.PHONY: all compiler assembler emulator pipeline clean
