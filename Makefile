SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps tests/reports/*.sps))

.PHONY: deps build test challenges bench clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss $(LEVEL) $(OBJ)

# A report is part of what the library promises: a file in tests/reports must write
# exactly its .stderr file to standard error, and any other test file nothing.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$(OBJ)/$*.stderr; expected=$(*:.sps=.stderr); \
	SCHEME='$(SCHEME)' $(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err \
	  || { cat $$err >&2; echo "FAIL $*: exit status" >&2; exit 1; }; \
	if [ ! -f $$expected ]; then expected=/dev/null; fi; \
	diff -u $$expected $$err || { echo "FAIL $*" >&2; exit 1; }

challenges: build
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/tests/challenges-test.so table
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/tests/editor-test.so table

bench: build
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --optimize-level $(LEVEL) --program bench/passing.ss

clean:
	rm -rf build
