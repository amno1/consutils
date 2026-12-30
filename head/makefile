LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/head

../bin/head: $(wildcard ../tools/*.lisp)
../bin/head: head.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
../bin/head: $(wildcard ../../cons-re/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/head
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "head/cli")'

clean:
	rm -f ../bin/head src/*.fasl
