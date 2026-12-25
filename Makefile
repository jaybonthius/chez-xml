SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
JSON_DIR ?= ../chez-json
CORPUS ?=
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test bench conformance tables clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss $(LEVEL) $(OBJ)

# chez-test reports a failure on standard error and still exits 0, so a test
# file that writes there fails.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

conformance: build
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS):$(JSON_DIR)/src::$(OBJ)/json' \
	  --compile-imported-libraries --optimize-level $(LEVEL) \
	  --program tests/conformance.sps

# Level 3 removes Chez's safety checks, so its figures show what they cost.
bench:
	$(CAP) $(SCHEME) -q --script bench/bench.ss $(SCHEME) $(JSON_DIR) $(CORPUS)

tables:
	$(CAP) $(SCHEME) -q --script gen-tables.ss

clean:
	rm -rf build
