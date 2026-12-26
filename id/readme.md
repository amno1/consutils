# id

## About

A clone of GNU `id` written in Common Lisp for SBCL: user and group ids and
names of the current process or of the named users, with `-u -g -G -n -r -z`
(and `-a` ignored; `-Z` declines as GNU does on a kernel without SELinux).

For usage of the `id` command see [the manual
page](https://man7.org/linux/man-pages/man1/id.1.html) installed on your system
or the [GNU
manual](https://www.gnu.org/software/coreutils/manual/coreutils.html#id-invocation).

## Differences from GNU

- The SELinux/SMACK context is not implemented: `-Z` prints GNU's refusal and
  there is no `context=` suffix, even on kernels that have those modules.

Everything not listed here is meant to work as in GNU `id`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Examples

```console
# Everything about a user
$ id root
uid=0(root) gid=0(root) groups=0(root)

# Just the user number, or the name
$ id -u root; id -un 0
0
root

# Group names
$ id -Gn root
root

# For the current user
$ id
```

## Use from the REPL

The `shellutils` system has one Lisp function for each program. Its keywords
follow the options of the command, and `(documentation 'sh:id 'function)` lists
them.

```lisp
(asdf:load-system :shellutils)

(sb-ext:add-package-local-nickname :sh :shellutils)

;; Everything about a user
(sh:id :target "root")
;; prints: uid=0(root) gid=0(root) groups=0(root)
;; => (:UID 0 :USER "root" :GID 0 :GROUP "root" :EUID 0 :EGID 0 :GROUPS ((0 . "root")))

;; Just the user number, or the name
(sh:id :target "root" :user t)
;; prints: 0
;; => 0
(sh:id :target "root" :user t :name t)
;; prints: root
;; => "root"

;; Group names
(sh:id :target "root" :groups t :name t)
;; prints: root
;; => ("root")

;; The current user
(sh:id)
```

## Requirements

Linux on x86-64 and SBCL. You will need `conslib` and
[`character-classes`](https://github.com/amno1/character-classes) cloned next to
the `consutils` repository.

## Building

```sh
make
```

To build type `make`. It will build `../bin/id`.

The file is a self-contained executable with the SBCL runtime embedded and
needs nothing else installed to run.

The build script will use the `sbcl-512` fork when present, and stock `SBCL`
otherwise; `make LISP=/path/to/sbcl` picks another SBCL build.

Run `make clean` to remove the built artifacts.

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `id`.

```sh
make -C .. test-id
# or directly:
sh tests/test-gnu.sh ../bin/id
```

The checks compare stdout, stderr and exit status over the option combinations
and user operands, also inside user namespaces where `unshare` works.
