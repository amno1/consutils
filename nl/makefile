# makefile -- build the nl program
LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/nl

../bin/nl: $(wildcard ../tools/*.lisp)
../bin/nl: nl.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
../bin/nl: $(wildcard ../../cons-re/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/nl
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "nl/cli")'

clean:
	rm -f ../bin/nl src/*.fasl
