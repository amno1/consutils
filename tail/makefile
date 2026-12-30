LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/tail

../bin/tail: $(wildcard ../tools/*.lisp)
../bin/tail: tail.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
../bin/tail: $(wildcard ../../cons-re/src/*.cl ../../sb-notify/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/tail
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "tail/cli")'

clean:
	rm -f ../bin/tail src/*.fasl
