# Attribute, nested and whole-array stores stay fast after a `start`

The rest of the fast paths that stopped for good at a program's first `start`
now take the container's own lock instead (ADR-23783 D3): stores into `@!a` and
`%!h`, `@m[$i][$j] = $v`, `%h<a>{$k} = $v`, `@a = ...`, `my ($a, $b) = ...` and
hot `for @a` loops.

| ns per operation | no thread | after a `start`, before | after | rakudo |
|---|---|---|---|---|
| `@!a[$i] = $v` | 305 | 2,652 | 317 | 407 |
| `%!h{$k} = $v` | 318 | 2,103 | 330 | 160 |
| `%!h{$k}++` | 274 | 838 | 292 | 45 |
| `@m[$i][$j] = $v` | 344 | 1,143 | 372 | 526 |
| `%h{$i}{$j} = $v` | 375 | 1,440 | 405 | 589 |
| `for @a { $s += $_ }`, per item | 0.10 | 0.79 | 0.12 | 2.90 |

`@a = ...` now also holds the array's lock while it swaps the contents. Two
threads assigning to one array without a lock could crash the interpreter
(#23783).
