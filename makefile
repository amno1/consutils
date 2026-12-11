LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive
CAT_TEST_MODE ?= quick
BENCH_FILE ?= $(CURDIR)/wc/tests/plato1g.txt
BENCH_RUNS ?= 5
HYPERFINE_RUNS ?= 7

SHELLUTILS_TESTS := shellutils/tests/test-shellutils.cl

CONSUTILS_DEPS := \
	consutils.asd \
	shellutils.asd \
	$(wildcard bundle/src/*.cl shellutils/src/*.cl common/src/*.cl */*.asd */src/*.cl */src/*/*.cl)

# Standalone programs that have their own per-directory makefile
MAKE_PROGS := \
	arch cat chroot date du echo env expr factor false grep groups hostid id \
	lbracket link logname nice nohup nproc pathchk pinky printenv printf \
	readlink runcon seq sed sleep stat stdbuf stty tee timeout tty uname wc yes

# Standalone programs built directly via their .asd file
ASD_PROGS := \
	basename dirname pwd true unlink uptime users who whoami

PROGS := $(sort $(MAKE_PROGS) basenc $(ASD_PROGS))

# Programs whose tests/test-gnu.sh takes ./<prog> from inside <prog>/
GNU_SH_PROGS := \
	arch chroot date du echo env expr factor false groups hostid id \
	link logname nice nohup nproc pathchk pinky printenv printf \
	readlink runcon seq sleep stat stdbuf tee timeout tty uname

TESTABLE_PROGS := $(sort $(GNU_SH_PROGS) basenc cat grep lbracket stty wc who)

WC_BENCH_TARGETS := \
	bench-wc-avx512 bench-wc-scaling bench-wc-chunk-size

# Shrinkwrapped programs: SBCL's elftool turns the core of a built program
# into an object file, which is linked with the runtime into one ELF file.
# SBCL_ROOT has to be the built source tree of the SBCL that LISP runs.
SBCL_ROOT ?= $(HOME)/repos/sbcl-512
SBCL_RT_DIR := $(SBCL_ROOT)/src/runtime
SBCL_RT_OBJS = $(filter-out $(SBCL_RT_DIR)/shrinkwrap-%.o \
	$(SBCL_RT_DIR)/standalone-%.o $(SBCL_RT_DIR)/%.pic.o \
	$(SBCL_RT_DIR)/sbcl.o,$(wildcard $(SBCL_RT_DIR)/*.o)) \
	$(wildcard $(SBCL_ROOT)/tlsf-bsd/tlsf/tlsf.o)
SBCL_OS_LIBS = $(or $(shell sed -n \
	's/^LIBS[[:space:]]*=[[:space:]]*//p;s/^OS_LIBS[[:space:]]*=[[:space:]]*//p' \
	$(SBCL_RT_DIR)/sbcl.mk 2>/dev/null),-ldl -lpthread -lzstd -lm)

CC ?= cc
SW_DIR := bin/shrinkwrap
SW_PROGS := $(sort $(PROGS) base32 base64 consutils)
SW_BINS := $(addprefix $(SW_DIR)/,$(SW_PROGS))

.PHONY: shrinkwrap shrinkwrap-bins clean-shrinkwrap

.PHONY: all bundle multicall symlinks programs build-all test test-shellutils test-all \
	bench bench-basenc bench-basenc-cli bench-basenc-data bench-cat bench-cat-hyperfine bench-wc \
	bench-wc-fastlwc bench-wc-in-memory bench-wc-array-vs-alien bench-wc-threshold \
	$(WC_BENCH_TARGETS) \
	clean clean-progs clean-all help \
	$(addprefix build-,$(PROGS) base64 base32) \
	$(addprefix test-,$(TESTABLE_PROGS)) \
	$(addprefix clean-,$(PROGS))

all: bundle

help:
	@echo "Build targets:"
	@echo "  bundle             Build ./bin/consutils and ./bin/libstdbuf.so (default)"
	@echo "  multicall          Build bundle if needed and link ./bin/multi/<applet> to it"
	@echo "  symlinks           Same as multicall"
	@echo "  programs           Build all $(words $(PROGS)) standalone programs into ./bin/"
	@echo "  build-all          Build bundle, links, and all standalone programs"
	@echo "  build-<prog>       Build standalone ./bin/<prog> (e.g. build-cat, build-wc)"
	@echo ""
	@echo "  shrinkwrap         Build all programs, then as single ELF files in $(SW_DIR)/"
	@echo ""
	@echo "Test targets:"
	@echo "  test               Run shellutils Lisp suite, stty/who parity tests, and bundle smoke tests"
	@echo "  test-shellutils    Run :shellutils Lisp unit tests only"
	@echo "  test-<prog>        Build (if needed) and run tests for <prog> ($(words $(TESTABLE_PROGS)) programs)"
	@echo "                     CAT_TEST_MODE=quick|full (default: $(CAT_TEST_MODE))"
	@echo "  test-all           Run 'test' plus every per-program test-<prog> suite"
	@echo ""
	@echo "Benchmark targets:"
	@echo "  bench              Run basenc, cat, and wc benchmark suites"
	@echo "  bench-basenc-data  Generate basenc/tests/bench/data/ and compile libb64shim.so"
	@echo "  bench-basenc       Run basenc 3x3 base64 benchmark -> basenc/tests/bench/3x3-result.txt"
	@echo "  bench-basenc-cli   Run basenc 3x3 all-encodings CLI benchmark -> basenc/tests/bench/3x3-cli-result.txt"
	@echo "  bench-cat          Quick best-of-$(BENCH_RUNS) cat vs GNU cat (BENCH_FILE, BENCH_RUNS)"
	@echo "  bench-cat-hyperfine Full hyperfine cat benchmark -> cat/tools/bench-report.md (HYPERFINE_RUNS)"
	@echo "  bench-wc           Run wc CLI benchmarks (avx512, scaling, chunk-size) on BENCH_FILE"
	@echo "  bench-wc-avx512    wc AVX-512 vs AVX-2 benchmark"
	@echo "  bench-wc-scaling   wc thread scaling benchmark"
	@echo "  bench-wc-chunk-size wc buffer/chunk-size benchmark"
	@echo "  bench-wc-in-memory wc pure in-memory SIMD kernel benchmark"
	@echo "  bench-wc-array-vs-alien wc aligned alien buffer vs pinned Lisp array benchmark"
	@echo "  bench-wc-threshold wc linear vs MT break-even threshold benchmark"
	@echo "  bench-wc-fastlwc   wc vs fastlwc-mt comparison (requires external fastlwc)"
	@echo ""
	@echo "Clean targets:"
	@echo "  clean              Remove bin/consutils, bin/multi/ and the bundle build files"
	@echo "  clean-progs        Remove the standalone programs and their build files"
	@echo "  clean-all          Run clean and clean-progs"

bundle: bin/consutils bin/libstdbuf.so

bin/libstdbuf.so: stdbuf/src/libstdbuf.c
	$(MAKE) -C stdbuf ../bin/libstdbuf.so

bin/consutils: $(CONSUTILS_DEPS)
	@mkdir -p bin
	$(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(let ((ql (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))) (when (probe-file ql) (load ql)))' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "consutils")'

multicall: bundle
	@mkdir -p bin/multi
	@for cmd in $$(bin/consutils --list); do \
		ln -sfn ../consutils "bin/multi/$$cmd"; \
	done
	@ln -sfn ../libstdbuf.so bin/multi/libstdbuf.so
	@echo "Created applet symlinks in ./bin/multi/"

symlinks: multicall

programs: $(addprefix build-,$(PROGS))

build-all: multicall programs

# The programs are built first, then wrapped by a second make, which sees
# their new timestamps.
shrinkwrap: programs bundle
	$(MAKE) shrinkwrap-bins LISP="$(LISP)"

shrinkwrap-bins: $(SW_BINS)
	ln -sfn lbracket '$(SW_DIR)/['
	ln -sfn lbracket $(SW_DIR)/test
	ln -sfn ../libstdbuf.so $(SW_DIR)/libstdbuf.so

$(SW_BINS): $(SW_DIR)/%: bin/% $(SBCL_RT_DIR)/sbcl
	@mkdir -p $(SW_DIR)
	$(LISP) --script $(SBCL_ROOT)/tools-for-build/elftool.lisp split $< $@.s
	$(CC) -no-pie -Wl,--export-dynamic -o $@ $@.s $@-core.o \
		$(SBCL_RT_OBJS) $(SBCL_OS_LIBS)
	rm -f $@.s $@-core.o

clean-shrinkwrap:
	rm -rf $(SW_DIR)

$(addprefix build-,$(MAKE_PROGS)): build-%:
	$(MAKE) -C $* LISP="$(LISP)"

$(addprefix build-,$(ASD_PROGS)): build-%:
	@mkdir -p bin
	rm -f bin/$*
	cd $* && $(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "$*")'

build-base64:
	@mkdir -p bin
	rm -f bin/base64
	cd basenc && $(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "base64")'

build-base32:
	@mkdir -p bin
	rm -f bin/base32
	cd basenc && $(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "base32")'

build-basenc: build-base64 build-base32
	@mkdir -p bin
	rm -f bin/basenc
	cd basenc && $(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "basenc")'

test-shellutils:
	$(LISP) $(LISPFLAGS) --eval '(require :asdf)' --load $(SHELLUTILS_TESTS)

test: multicall test-shellutils
	@if [ -x /usr/bin/stty ]; then \
		sh stty/tests/test-gnu.sh ./bin/multi/stty; \
		LISP="$(LISP)" sh tests/stty/run-tests.sh ./bin/multi/stty; \
	else \
		echo "Skipping stty GNU parity tests (no /usr/bin/stty)"; \
	fi
	@if [ -x /usr/bin/who ]; then \
		LISP="$(LISP)" sh tests/who/run-tests.sh ./bin/consutils; \
	else \
		echo "Skipping who golden tests (no /usr/bin/who)"; \
	fi
	bin/consutils --list | wc -l
	bin/consutils basename /usr/bin/sort
	bin/consutils [ -f consutils.asd ]
	bin/consutils true
	! bin/consutils false
	bin/consutils wc -l consutils.asd
	@echo "Bundle smoke tests passed."

$(addprefix test-,$(GNU_SH_PROGS)): test-%: build-%
	cd $* && sh tests/test-gnu.sh ../bin/$*

test-lbracket: build-lbracket
	cd lbracket && sh tests/test-gnu.sh ../bin/[

test-cat: build-cat
	$(MAKE) -C cat test-kernels LISP="$(LISP)"
	cd cat && sh tests/test-gnu.sh ../bin/cat $(CAT_TEST_MODE)

test-grep: build-grep
	$(MAKE) -C grep test LISP="$(LISP)"

test-wc: build-wc
	$(MAKE) -C wc test LISP="$(LISP)"

test-basenc: build-basenc
	cd basenc && $(LISP) $(LISPFLAGS) --load tests/test-kernels.lisp
	cd basenc && $(LISP) $(LISPFLAGS) --load tests/test-gnu-decode.lisp
	BIN="$(CURDIR)/bin" sh basenc/tests/test-gnu-cli.sh

test-stty: build-stty
	@if [ -x /usr/bin/stty ]; then \
		sh stty/tests/test-gnu.sh ./bin/stty; \
		LISP="$(LISP)" sh tests/stty/run-tests.sh ./bin/stty; \
	else \
		echo "Skipping stty tests (no /usr/bin/stty)"; \
	fi

test-who: bundle
	@if [ -x /usr/bin/who ]; then \
		LISP="$(LISP)" sh tests/who/run-tests.sh ./bin/consutils; \
	else \
		echo "Skipping who tests (no /usr/bin/who)"; \
	fi

test-all:
	@failed=""; passed=""; \
	run_target() { \
		echo ""; \
		echo "========================================"; \
		echo "RUNNING: make $$1"; \
		echo "========================================"; \
		if $(MAKE) --no-print-directory "$$1" LISP="$(LISP)" CAT_TEST_MODE="$(CAT_TEST_MODE)"; then \
			passed="$$passed $$1"; \
		else \
			failed="$$failed $$1"; \
		fi; \
	}; \
	run_target test; \
	for p in $(TESTABLE_PROGS); do \
		run_target "test-$$p"; \
	done; \
	echo ""; \
	echo "========================================"; \
	echo "SUMMARY"; \
	echo "========================================"; \
	echo "Passed:$$passed"; \
	if [ -n "$$failed" ]; then \
		echo "Failed:$$failed"; \
		exit 1; \
	fi; \
	echo "All test targets passed."

wc/tests/plato1g.txt:
	$(MAKE) -C wc tests/plato1g.txt LISP="$(LISP)"

basenc/tests/bench/libb64shim.so: basenc/tests/bench/shim.c
	cd basenc/tests/bench && cc -O2 -shared -fPIC shim.c -lsimdutf -o libb64shim.so

BENCH_DATA_DEP := $(if $(filter $(CURDIR)/wc/tests/plato1g.txt,$(BENCH_FILE)),wc/tests/plato1g.txt)

bench-basenc-data:
	sh basenc/tests/bench/make-data.sh

bench-basenc: basenc/tests/bench/libb64shim.so
	@test -d basenc/tests/bench/data || sh basenc/tests/bench/make-data.sh
	LISP="$(LISP)" $(LISP) --script basenc/tests/bench/3x3.lisp "" basenc/tests/bench/3x3-result.txt

basenc/tests/bench/basenc-generic: basenc/basenc.asd basenc/src/*.cl basenc/src/*/*.cl
	@mkdir -p bin
	@rm -f basenc/tests/bench/basenc-generic bin/basenc
	@cd basenc && BASENC_NO_SIMD=1 $(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:compile-system :basenc/api :force t)' \
		--eval '(asdf:compile-system :basenc-common :force t)' \
		--eval '(asdf:make "basenc")' >/dev/null
	@mv bin/basenc basenc/tests/bench/basenc-generic
	@cd basenc && $(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:compile-system :basenc/api :force t)' \
		--eval '(asdf:compile-system :basenc-common :force t)' >/dev/null
	@$(MAKE) build-basenc >/dev/null

bench-basenc-cli: build-basenc basenc/tests/bench/basenc-generic
	@test -f basenc/tests/bench/data/random-64k.b58 || sh basenc/tests/bench/make-data.sh
	LISP="$(LISP)" $(LISP) --script basenc/tests/bench/3x3-cli.lisp basenc/tests/bench/3x3-cli-result.txt

bench-cat: build-cat $(BENCH_DATA_DEP)
	OURS="$(CURDIR)/bin/cat" bash cat/tools/bench.sh "$(BENCH_FILE)" "$(BENCH_RUNS)"

bench-cat-hyperfine: build-cat $(BENCH_DATA_DEP)
	@command -v hyperfine >/dev/null 2>&1 || { echo "Error: hyperfine not found in PATH" >&2; exit 1; }
	OURS="$(CURDIR)/bin/cat" bash cat/tools/bench-hyperfine.sh "$(BENCH_FILE)" "$(HYPERFINE_RUNS)" > cat/tools/bench-report.md
	@echo "Wrote cat/tools/bench-report.md"

bench-wc-avx512: build-wc $(BENCH_DATA_DEP)
	bash wc/tools/bench-avx512-vs-avx2.sh "$(BENCH_FILE)"

bench-wc-scaling: build-wc $(BENCH_DATA_DEP)
	bash wc/tools/bench-scaling.sh "$(BENCH_FILE)"

bench-wc-chunk-size: build-wc $(BENCH_DATA_DEP)
	bash wc/tools/bench-chunk-size.sh "$(BENCH_FILE)"

bench-wc-in-memory: $(BENCH_DATA_DEP)
	SBCL_BIN="$(LISP)" bash wc/tools/bench-in-memory.sh "$(BENCH_FILE)"

bench-wc-array-vs-alien: $(BENCH_DATA_DEP)
	SBCL_BIN="$(LISP)" bash wc/tools/bench-array-vs-alien.sh "$(BENCH_FILE)"

bench-wc-threshold: $(BENCH_DATA_DEP)
	SBCL_BIN="$(LISP)" bash wc/tools/bench-threshold.sh "$(BENCH_FILE)"

bench-wc-fastlwc: build-wc $(BENCH_DATA_DEP)
	bash wc/tools/bench-compare-fastlwc.sh "$(BENCH_FILE)"

bench-wc: $(WC_BENCH_TARGETS)

bench: bench-basenc bench-cat bench-wc

$(addprefix clean-,$(MAKE_PROGS)): clean-%:
	$(MAKE) -C $* clean

$(addprefix clean-,$(ASD_PROGS)): clean-%:
	rm -f bin/$* $*/src/*.fasl $*/*.fasl

clean-basenc:
	rm -f bin/basenc bin/base64 bin/base32 basenc/tests/bench/basenc-generic \
		basenc/src/*.fasl basenc/src/kernels/*.fasl basenc/*.fasl basenc/tests/*.fasl

clean-progs: $(addprefix clean-,$(PROGS))

clean:
	rm -f bin/consutils bundle/src/*.fasl stdbuf/libstdbuf.so
	rm -rf bin/multi
	test -e bin/stdbuf || rm -f bin/libstdbuf.so
	rm -f consutils libstdbuf.so

clean-all: clean clean-progs clean-shrinkwrap
