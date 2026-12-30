LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/link

../bin/link: $(wildcard ../tools/*.lisp)
../bin/link: link.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/link
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "link/cli")'

clean:
	rm -f ../bin/link
