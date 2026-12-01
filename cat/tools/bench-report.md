# cat against GNU cat

File `plato1g.txt` (1024 MiB), page cache warm, 7 runs after 2 warm-ups per command,
wall time measured by hyperfine 2.0.0 (shell start-up subtracted).
GNU: cat (GNU coreutils) 9.12.  Ours: cat (CL consutils) 0.1.0, default settings.
Machine: AMD Ryzen AI 9 365 w/ Radeon 880M, 20 threads.

## to /dev/null

| mode  | GNU mean | ours mean | ours / GNU | GNU min | ours min |
|:------|---------:|----------:|-----------:|--------:|---------:|
| plain |    31 ms |     39 ms |      0.80x |   28 ms |    37 ms |
| -n    |   571 ms |    167 ms |      3.41x |  560 ms |   152 ms |
| -A    |   426 ms |    142 ms |      3.00x |  418 ms |   132 ms |
| -s    |   452 ms |    121 ms |      3.73x |  445 ms |   107 ms |
| -E    |   466 ms |    135 ms |      3.46x |  451 ms |   125 ms |
| -T    |   451 ms |     47 ms |      9.54x |  441 ms |    42 ms |
| -v    |   420 ms |     55 ms |      7.65x |  411 ms |    46 ms |

## to a pipe (wc -c)

| mode  | GNU mean | ours mean | ours / GNU | GNU min | ours min |
|:------|---------:|----------:|-----------:|--------:|---------:|
| plain |    67 ms |     85 ms |      0.79x |   59 ms |    78 ms |
| -n    |   711 ms |    365 ms |      1.95x |  688 ms |   333 ms |
| -A    |   563 ms |    330 ms |      1.71x |  550 ms |   281 ms |
| -s    |   582 ms |    289 ms |      2.01x |  563 ms |   268 ms |
| -E    |   581 ms |    294 ms |      1.98x |  571 ms |   271 ms |
| -T    |   591 ms |    225 ms |      2.63x |  560 ms |   211 ms |
| -v    |   557 ms |    230 ms |      2.42x |  536 ms |   191 ms |

## to a regular file

| mode  | GNU mean | ours mean | ours / GNU | GNU min | ours min |
|:------|---------:|----------:|-----------:|--------:|---------:|
| plain |   226 ms |    238 ms |      0.95x |  220 ms |   227 ms |
| -n    |   780 ms |    371 ms |      2.10x |  751 ms |   362 ms |
| -A    |   596 ms |    325 ms |      1.83x |  582 ms |   304 ms |
| -s    |   632 ms |    318 ms |      1.99x |  619 ms |   287 ms |
| -E    |   664 ms |    333 ms |      1.99x |  651 ms |   316 ms |
| -T    |   638 ms |    229 ms |      2.78x |  627 ms |   217 ms |
| -v    |   606 ms |    242 ms |      2.51x |  581 ms |   222 ms |

## kernels, one thread, to /dev/null

| mode |    GNU |        generic |           avx2 |         avx512 |
|:-----|-------:|---------------:|---------------:|---------------:|
| -n   | 569 ms | 440 ms (1.29x) | 254 ms (2.24x) | 240 ms (2.37) |
| -A   | 436 ms | 540 ms (0.81x) | 236 ms (1.85x) | 208 ms (2.10) |
| -v   | 426 ms | 446 ms (0.96x) | 119 ms (3.59x) |  99 ms (4.29) |

"ours / GNU" above 1 means this cat is faster.  Kernel table: speed-up over GNU in parentheses.
