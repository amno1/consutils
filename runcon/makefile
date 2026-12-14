LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/runcon

../bin/runcon: runcon.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/runcon
	$(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "runcon")'

clean:
	rm -f ../bin/runcon src/*.fasl
