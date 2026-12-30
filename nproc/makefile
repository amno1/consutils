LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/nproc

../bin/nproc: $(wildcard ../tools/*.lisp)
../bin/nproc: nproc.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/nproc
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "nproc/cli")'

clean:
	rm -f ../bin/nproc src/*.fasl
