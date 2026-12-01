# pinky

Everything not listed here is meant to work as in GNU `pinky`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

None known.

## About

A GNU `pinky` clone for SBCL: lightweight `finger`-style user information in
short (`/var/run/utmp` session table) and long (`-l` passwd / `.project` / `.plan`)
formats. Checked against GNU `pinky` 9.12 by `tests/test-gnu.sh`.

```sh
make
sh tests/test-gnu.sh ../bin/pinky
```

Structure follows `who` and the other utilities: `packages.cl`, `common.cl`,
`common/src/utmp.cl` (Linux 384-byte `utmp(5)` record parser), `api.cl` (GECOS `&` fullname
expansion, `idle_string`, `time_string`, `--lookup` DNS canonicalization, TTY stat,
formatters), `cli-options.cl`, `driver.cl`, `main.cl`.
