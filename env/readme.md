# env

## About

A clone of GNU `env` written in Common Lisp for SBCL: runs a program in a
modified environment (or prints the modified environment). `--quoting-style`
and `--env0-from` are from coreutils git and in no release yet.

For general information about the `env` command see the [Wikipedia
article](https://en.wikipedia.org/wiki/Env). For usage see [the manual
page](https://man7.org/linux/man-pages/man1/env.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#env-invocation).

## Differences from GNU

None known.

Everything not listed here is meant to work as in GNU `env`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Run a program with an extra variable
$ FOO=1 env sh -c 'echo $FOO'
1

# Set a variable for one command
$ env A=1 B=2 sh -c 'echo $A $B'
1 2

# Remove a variable
$ A=1 env -u A sh -c 'echo "[$A]"'
[]

# Start with an empty environment
$ env -i A=1 sh -c 'echo $A'
1

# Run in another directory
$ env -C /usr pwd
/usr
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:env 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Run a program with an extra variable
(sh:env :set '("FOO=1") :command '("sh" "-c" "echo $FOO"))
;; prints: 1
;; => 0

;; Remove a variable
(sh:env :unset '("HOME") :command '("sh" "-c" "echo \"[$HOME]\""))
;; prints: []
;; => 0

;; Run in another directory
(sh:env :chdir "/usr" :command '("pwd"))
;; prints: /usr
;; => 0
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/env`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `env`.

```sh
make -C .. test-env
# or directly:
sh tests/test-gnu.sh ../bin/env
```
