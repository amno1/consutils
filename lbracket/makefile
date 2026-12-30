LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/[ ../bin/test

../bin/[: ../bin/lbracket
	ln -sfn lbracket '../bin/['

../bin/test: ../bin/lbracket
	ln -sfn lbracket ../bin/test

../bin/lbracket: $(wildcard ../tools/*.lisp)
../bin/lbracket: lbracket.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/lbracket
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "lbracket/cli")'

clean:
	rm -f '../bin/[' ../bin/test ../bin/lbracket
