LISP ?= $(if $(wildcard $(HOME)/repos/sbcl-512/run-sbcl.sh),$(HOME)/repos/sbcl-512/run-sbcl.sh,sbcl)
LISPFLAGS := --noinform --no-userinit --non-interactive
CC ?= gcc
CFLAGS ?= -O2 -Wall -Wextra

.PHONY: all clean

all: ../bin/stdbuf ../bin/libstdbuf.so

../bin/stdbuf: stdbuf.asd $(wildcard src/*.cl ../../conslib/*.asd ../../conslib/src/*.cl)
	@mkdir -p ../bin
	rm -f ../bin/stdbuf
	$(LISP) $(LISPFLAGS) \
		--eval '(require :asdf)' \
		--eval '(push (uiop:getcwd) asdf:*central-registry*)' \
		--eval '(asdf:make "stdbuf")'

../bin/libstdbuf.so: libstdbuf.so
	@mkdir -p ../bin
	rm -f $@
	cp libstdbuf.so $@

libstdbuf.so: src/libstdbuf.c
	$(CC) $(CFLAGS) -shared -fPIC -o $@ $<

clean:
	rm -f ../bin/stdbuf ../bin/libstdbuf.so libstdbuf.so src/*.fasl
