SCHEME ?= scheme
CAP ?=
PREFIX ?= $(HOME)/.local
ANALYSIS_DIR ?= ../chez-analysis
FMT_DIR ?= ../chez-fmt
LANG_DIR ?= ../chez-lang
OBJ := build/obj
DEPENDENCIES := $(ANALYSIS_DIR)/build/obj/src:$(FMT_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:tests/lib::$(OBJ)/tests/lib:$(DEPENDENCIES)
# Tests build and damage the patched expander in a cache of their own,
# never in the user's.
TEST_CACHE ?= /tmp/cz-tests-$(shell id -u)
RUN := env XDG_CACHE_HOME=$(TEST_CACHE) ANALYSIS_DIR=$(abspath $(ANALYSIS_DIR)) FMT_DIR=$(abspath $(FMT_DIR)) \
  LANG_DIR=$(abspath $(LANG_DIR)) \
  $(SCHEME) --libdirs $(LIBDIRS) --script tests/run.ss
BUILD_TIMEOUT ?= 600
TEST_TIMEOUT ?= 300
LONG_TIMEOUT ?= 7200
TESTS := $(sort $(wildcard tests/*-test.sps))
PROGRAMS := czlsp czlint czlsp-worker czlsp-build-expander
SCHEME_PATH = $(abspath $(shell command -v $(SCHEME)))
BINDIR = $(abspath $(PREFIX))/bin
LIBEXEC = $(abspath $(PREFIX))/lib/czlsp

.PHONY: deps build expander docs test test-corpus fuzz perf install clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(ANALYSIS_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build
	$(MAKE) -C $(FMT_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' ANALYSIS_DIR=$(abspath $(ANALYSIS_DIR)) build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) timeout $(BUILD_TIMEOUT) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss $(ANALYSIS_DIR)/src
	ln -sfn ../../lib/ChezScheme build/bin/expander-src

# Builds the patched expander into the cache the tools use, as the first
# analysis would; it needs the submodule lib/ChezScheme and, inside it,
# nanopass (git -C lib/ChezScheme submodule update --init nanopass).
expander: build
	$(CAP) timeout $(BUILD_TIMEOUT) $(SCHEME) -q --program build/bin/czlsp-build-expander.so \
	  lib/ChezScheme "$${XDG_CACHE_HOME:-$$HOME/.cache}/cz/expander"

# Regenerates the documentation data from a Chez Scheme source tree and
# the R6RS report and libraries as text pages:
# make docs CHEZ_SOURCE=DIR R6RS=DIR
docs:
	$(CAP) timeout $(BUILD_TIMEOUT) $(SCHEME) -q --script tools/generate-docs.ss "$(CHEZ_SOURCE)" "$(R6RS)" src/lsp/docs-data.sls

# One process per test file, so a crash or leaked global state stays inside
# its file.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/$(*:.sps=.so)

test-corpus: build
	$(CAP) timeout $(LONG_TIMEOUT) $(RUN) ./$(OBJ)/tests/analysis-corpus.so
	$(CAP) timeout $(LONG_TIMEOUT) $(RUN) ./$(OBJ)/tests/expander-corpus.so
	$(CAP) timeout $(LONG_TIMEOUT) $(RUN) ./$(OBJ)/tests/rename-corpus.so

fuzz: build
	$(CAP) timeout $(LONG_TIMEOUT) $(RUN) ./$(OBJ)/tests/lsp-fuzz.so

perf: build
	$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/tests/lsp-perf.so
	$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/tests/analysis-perf.so
	$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/tests/navigation-perf.so
	$(CAP) timeout $(TEST_TIMEOUT) $(RUN) ./$(OBJ)/tests/formatting-perf.so
	$(CAP) timeout $(LONG_TIMEOUT) $(RUN) ./$(OBJ)/tests/index-perf.so
	$(CAP) timeout $(LONG_TIMEOUT) $(RUN) ./$(OBJ)/tests/verification-perf.so

# The programs find the worker, the expander builder and the expander's
# sources beside themselves; the launchers run them with the Chez that
# built them, whose version the compiled programs must match.
install: build
	@test -f lib/ChezScheme/nanopass/nanopass.ss || \
	  { echo "install: lib/ChezScheme/nanopass is missing; run git -C lib/ChezScheme submodule update --init nanopass"; exit 1; }
	rm -rf $(LIBEXEC)
	mkdir -p $(BINDIR) $(LIBEXEC)/expander-src/nanopass
	cp $(PROGRAMS:%=build/bin/%.so) $(LIBEXEC)/
	cp -R lib/ChezScheme/s lib/ChezScheme/LICENSE lib/ChezScheme/NOTICE $(LIBEXEC)/expander-src/
	cp -R lib/ChezScheme/nanopass/nanopass.ss lib/ChezScheme/nanopass/nanopass lib/ChezScheme/nanopass/Copyright \
	  $(LIBEXEC)/expander-src/nanopass/
	for p in czlsp czlint; do \
	  printf '#!/bin/sh\nexec "%s" -q --program "%s" "$$@"\n' '$(SCHEME_PATH)' "$(LIBEXEC)/$$p.so" > $(BINDIR)/$$p; \
	  chmod +x $(BINDIR)/$$p; \
	done

clean:
	rm -rf build
