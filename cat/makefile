# Build with the AVX-512 SBCL fork when it is there, else plain sbcl.
LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)

LISPFLAGS := --noinform --no-userinit --non-interactive

PROGRAM := ../bin/cat

.PHONY: all test test-kernels test-gnu clean

all: $(PROGRAM)

$(PROGRAM): $(wildcard ../tools/*.lisp)
$(PROGRAM): cat.asd $(wildcard src/*.cl src/kernels/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f $(PROGRAM)
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "cat/cli")'

test: test-kernels test-gnu

# Randomised comparison of the formatting kernels with a reference model.
test-kernels:
	$(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:load-system "cat/api")' \
		--load tests/test-kernels.lisp \
		--eval '(unless (cat-test:run-tests) (sb-ext:exit :code 1))'

# The built program against the installed GNU cat.
test-gnu: $(PROGRAM)
	sh tests/test-gnu.sh $(PROGRAM)

clean:
	rm -f *.fasl src/*.fasl src/kernels/*.fasl tests/*.fasl $(PROGRAM)
