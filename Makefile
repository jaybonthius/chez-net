SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
OBJ := build/obj
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps)) tests/resolver.ss

.PHONY: deps layout build test interop consumer clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# The numbers and struct layouts differ between systems and machines, so
# generate them from the local headers.
LAYOUT ?= build/net/layout.ss

layout: $(LAYOUT)

$(LAYOUT): src/net/layout.c
	@mkdir -p $(dir $@)
	$(CC) -o $(basename $@) src/net/layout.c
	$(basename $@) > $@.new && mv $@.new $@

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build: layout
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss

# One process per test file. A file fails when it exits non-zero or writes
# to standard error.
test: $(TESTS:%=run/%) interop consumer

build/resolver.so: tests/resolver.c
	@mkdir -p build
	$(CC) -shared -fPIC -pthread -o $@ $<

run/tests/resolver.ss: build/resolver.so

interop: build
	$(CAP) env SCHEME=$(SCHEME) python3 tests/peer.py

# A source installation has neither the build directory nor the source
# search path used by build.ss. Load the result without its sources too.
consumer:
	rm -rf build/consumer
	mkdir -p build/consumer/build/obj/src/net
	cp -R src Makefile build/consumer/
	$(MAKE) -s -C build/consumer layout LAYOUT=src/net/build/net/layout.ss
	cd build/consumer && $(CAP) $(SCHEME) --libdirs src::build/obj/src --script ../../tests/consumer.ss
	cd build/consumer && $(CAP) $(SCHEME) --libdirs build/obj/src --script ../../tests/consumer.ss

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) env SCHEME=$(SCHEME) $(SCHEME) --libdirs '$(LIBDIRS)' \
	  $(if $(filter %.ss,$*),--script $*,--program ./$(OBJ)/$(*:.sps=.so)) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

clean:
	rm -rf build
