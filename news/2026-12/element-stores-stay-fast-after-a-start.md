# Element stores stay fast after a `start`

Once a program had started one thread, every `@a[$i] = $v`, `@a.push($v)`,
`%h{$k} = $v`, `%h{$k}++` and `%h{$k}:delete` left the fast paths for the rest
of the process, even when the thread had long finished. These paths now take
the container's own lock for the access, and a hot loop over one array keeps
that lock for a stretch of up to 256 iterations (ADR-23783 D3 and D4).

| ns per operation, after one finished `start` | before | after |
|---|---|---|
| `@a[$i % 16] = $i` | 1,988 | 13 |
| the same, `@a` bound with `:=` | 341 | 14 |
| `@a.push($i)` | 537 | 7 |
| `$s = @a[$i % 16]` | 83 | 4 |
| `%h{$i % 16} = $i` | 687 | 62 |
| four threads storing into one array (wall) | 201 | 4 |

Rakudo takes 75 to 95 ns for the last row on the same machine
(#23783, #19582).
