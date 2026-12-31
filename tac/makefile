# makefile -- build the tac program
LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/tac

../bin/tac: $(wildcard ../tools/*.lisp)
../bin/tac: tac.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
../bin/tac: $(wildcard ../../cons-re/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/tac
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "tac/cli")'

clean:
	rm -f ../bin/tac src/*.fasl
