LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

.PHONY: all clean

all: ../bin/date

../bin/date: $(wildcard ../tools/*.lisp)
../bin/date: date.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/date
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "date/cli")'

clean:
	rm -f ../bin/date
