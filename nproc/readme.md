# nproc

Everything not listed here is meant to work as in GNU `nproc`; anything else that
differs is a bug. As in all programs here, `--help` ends with this project's bug
address, `--version` names this port, and messages are in English and quote with
`'…'` in every locale; some
show non-ASCII text as escapes such as `'\303\251'`.

## Differences from GNU

- Linux only: gnulib's fallbacks for other systems are not ported.

## About

A GNU `nproc` clone for SBCL: the number of processing units available to the process (`--all` for the installed ones,
`--ignore=N` to leave some out). Checked against GNU nproc 9.12 by `tests/test-gnu.py`: 971 comparisons of stdout, stderr
and exit status over 24 environment variants (`OMP_NUM_THREADS`, `OMP_THREAD_LIMIT`), 35 option lists, CPU affinity masks
(`taskset`) and cgroup CPU quotas (transient `systemd-run --user` scopes with `CPUQuota=`). A fake `nproc` fails 959 of them.

```
make
sh tests/test-gnu.sh ../bin/nproc
```

Structure follows the other utilities: `packages.cl`, `common.cl` (`sched_getaffinity`, `sched_getscheduler`, `sysconf` through
`sb-alien`), `api.cl` (`num-processors`), `cli-options.cl`, `driver.cl`, `main.cl`.
