LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/sleep

../bin/sleep: $(wildcard ../tools/*.lisp)
../bin/sleep: sleep.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/sleep
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "sleep/cli")'

clean:
	rm -f ../bin/sleep src/*.fasl
