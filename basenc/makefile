# Build ../bin/basenc, ../bin/base64 and ../bin/base32.
LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive

PROGRAMS := ../bin/basenc ../bin/base64 ../bin/base32
SOURCES := $(wildcard *.asd src/*.cl src/*/*.cl ../../conslib/*.asd \
	../../conslib/src/*.cl)

.PHONY: all clean

all: $(PROGRAMS)

# The stem is the name of both the program and its system.
$(PROGRAMS): $(wildcard ../tools/*.lisp)
$(PROGRAMS): ../bin/%: $(SOURCES)
	@mkdir -p ../bin
	rm -f $@
	$(LISP) $(LISPFLAGS) --load ../tools/build-program.lisp \
		--eval '(build-program "$*/cli")'

clean:
	rm -f $(PROGRAMS) tests/bench/basenc-generic *.fasl src/*.fasl \
		src/kernels/*.fasl tests/*.fasl
