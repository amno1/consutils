LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/nice

../bin/nice: $(wildcard ../tools/*.lisp)
../bin/nice: nice.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/nice
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "nice/cli")'

clean:
	rm -f ../bin/nice src/*.fasl
