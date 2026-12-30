LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

all: ../bin/cut

../bin/cut: $(wildcard ../tools/*.lisp)
../bin/cut: cut.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl \
                              ../../cons-re/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/cut
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "cut/cli")'

# The mask kernels and the scanner against the scalar code.
test-masks:
	$(LISP) $(LISPFLAGS) --load tests/test-masks.lisp

.PHONY: all test-masks clean

clean:
	rm -f ../bin/cut src/*.fasl
