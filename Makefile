# Builds the back end with gfortran and tests it. FortFront stands beside fortback,
# FortOS is downloaded at a fixed commit for the byte input and output of host programs.
FORTOS_COMMIT := 2e3e24f6a648faa754ca3032650c5716e00e2c0b
FORTOS := build/fortos-$(FORTOS_COMMIT)
FORTFRONT := $(if $(wildcard fortfront/src),,../)fortfront/src
B := build
vpath %.f90 src
.DELETE_ON_ERROR:

SHARED := $(FORTFRONT)/buffers.f90 $(FORTFRONT)/names.f90
IR := ir.f90 ir_text.f90 processor.f90 real_arithmetic.f90 fixed_data.f90 values.f90 edges.f90 memory.f90 branches.f90 copies.f90 promotion.f90 simplify.f90 temporaries.f90 loops.f90 fixed_conditions.f90 places.f90 addresses.f90 strides.f90 number_ranges.f90 vector_loops.f90 vector_lanes.f90 vector_places.f90 vector_code.f90 vectors.f90 bundles.f90 register_calls.f90 counters.f90 fused.f90 registers.f90 a2_lines.f90 instructions.f90 wide_code.f90 machine_code.f90 optimiser.f90 a2_output.f90

all: $(B)/host-ir_to_a2 $(B)/host-object_file

$(B)/ir_to_a2.f90: $(SHARED) $(IR) ir_to_a2.f90
	@mkdir -p $(B)
	cat $^ > $@
$(B)/object_file.f90: $(FORTFRONT)/buffers.f90 object_file.f90
	@mkdir -p $(B)
	cat $^ > $@

define fetch
	@mkdir -p $(@D)
	git -C $(@D) init -q
	git -C $(@D) fetch -q --depth 1 https://github.com/lazy-fortran/$(1) $(2)
	git -C $(@D) -c advice.detachedHead=false checkout -q FETCH_HEAD
endef
build/fortos-$(FORTOS_COMMIT)/Makefile:
	$(call fetch,fortos,$(FORTOS_COMMIT))
$(FORTOS)/tests/host/bytes.f90: | build/fortos-$(FORTOS_COMMIT)/Makefile

# By gfortran, with all checks
$(B)/host-%: $(B)/%.f90 $(FORTOS)/tests/host/bytes.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Werror -O1 -g -fcheck=all -fsanitize=undefined -fno-sanitize-recover -J $@-files -o $@ $^

$(B)/test-real_arithmetic: src/ir.f90 src/real_arithmetic.f90 test/real_arithmetic.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Werror -O2 -J $@-files -o $@ $^

# Regression golden: written with the first optimiser, for which test-ir of ffc ran the same program with the expected
# output. It changes only with a stated reason.
test: $(B)/host-ir_to_a2 $(B)/test-real_arithmetic $(B)/test-eu_instructions
	$(B)/test-real_arithmetic && echo "real arithmetic has the bits of the processor"
	$(B)/host-ir_to_a2 < test/control.ir > $(B)/control.a2
	cmp $(B)/control.a2 test/control.a2.golden && echo "ir_to_a2 writes the golden A2"
	$(B)/test-eu_instructions && echo "EU instructions have the bytes of the assembler"

# The encoder of the EU against the bytes of an independent assembler
$(B)/test-eu_instructions: src/eu_instructions.f90 test/eu_instructions.f90
	@mkdir -p $@-files
	gfortran -std=f2018 -Wall -Werror -O1 -g -fcheck=all -J $@-files -o $@ $^

# Asks iga64 of the Intel Graphics Compiler (MIT) itself, if it is there: it has to read our bytes as instructions of generation 9,
# make the same bytes of what it read, and see the last message as the end of the thread for the thread spawner
IGA := iga64
compare-eu: $(B)/test-eu_instructions
	$< $(B)/eu.bin
	$(IGA) -p=9 -d $(B)/eu.bin -o $(B)/eu.asm
	$(IGA) -p=9 -a $(B)/eu.asm -o $(B)/eu.again
	cmp $(B)/eu.bin $(B)/eu.again
	tail -n 3 $(B)/eu.asm | grep "{EOT}.*spawner; end of thread"

.PHONY: all test compare-eu
