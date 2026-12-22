# id

## About

A GNU `id` clone for SBCL: user and group ids and names of the current process or of the named users, with
`-u -g -G -n -r -z` (and `-a` ignored; `-Z` declines as GNU does on a kernel without SELinux). Checked against
GNU id 9.12 by `tests/test-gnu.py`: 1238 comparisons of stdout, stderr and exit status over every option
combination, 22 user operands (names, numbers, unknown, empty, `+0`, `user:group`), several operands in one
call, permuted arguments, and the same inside user namespaces (`unshare -r` and `unshare -U`; `setpriv --groups` is not permitted there, so supplementary groups beyond
the user's own are only compared for the normal user) where the ids differ from the usual ones. A fake `id` fails nearly all of them.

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

`make` builds `../bin/id`. The file is a self-contained executable with the
SBCL runtime and needs nothing else installed. It uses
`~/repos/sbcl-512/run-sbcl.sh` when present, and stock `sbcl` otherwise; `make
LISP=/path/to/sbcl` picks another SBCL build. `make clean` removes built
artifacts.

```sh
make
```

## Testing

`tests/test-gnu.sh` compares output, diagnostics, and exit status with GNU `id`.

```sh
make -C .. test-id
# or directly:
sh tests/test-gnu.sh ../bin/id
```
