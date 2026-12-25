SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
CORPUS ?=
MUTATIONS ?= 50000
SEED ?= 1
# The W3C XML Conformance Test Suite, fetched rather than kept here.
XMLTS_URL := https://www.w3.org/XML/Test/xmlts20130923.tar.gz
XMLTS_SHA256 := 9b61db9f5dbffa545f4b8d78422167083a8568c59bd1129f94138f936cf6fc1f
XMLCONF := build/xmlts20130923/xmlconf
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test bench conformance differential clean $(TESTS:%=run/%)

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

$(XMLCONF)/xmlconf.xml:
	mkdir -p build/xmlts20130923
	curl -fsSL -o build/xmlts.tar.gz $(XMLTS_URL)
	echo '$(XMLTS_SHA256)  build/xmlts.tar.gz' | shasum -a 256 -c
	tar -xzf build/xmlts.tar.gz -C build/xmlts20130923

conformance: build $(XMLCONF)/xmlconf.xml
	$(CAP) $(SCHEME) -q --libdirs '$(LIBDIRS)' --program tests/conformance.sps $(XMLCONF)

# Needs Python 3 with its Expat.
differential: build $(XMLCONF)/xmlconf.xml
	$(CAP) python3 tests/differential.py --scheme $(SCHEME) --libdirs '$(LIBDIRS)' \
	  --suite $(XMLCONF) --mutations $(MUTATIONS) --seed $(SEED) $(CORPUS)

# Level 3 removes Chez's safety checks, so its figures show what they cost.
bench:
	$(CAP) $(SCHEME) -q --script bench/bench.ss $(SCHEME) $(CORPUS)

clean:
	rm -rf build
