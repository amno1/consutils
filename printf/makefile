LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/printf

../bin/printf: printf.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/printf
	$(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "printf")'

clean:
	rm -f ../bin/printf src/*.fasl
