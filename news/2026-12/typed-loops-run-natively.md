# A loop with typed variables, `next` or `last` runs as native code

A loop over machine integers and floats runs as native code (ADR-19288), but only if every operation
in its body is on a list. Writing a type on a variable took a loop off that list and made it about
100 times slower. The list now has the ordinary spellings of a loop (ADR-18034, #12151, #18034):

- declarations and loop parameters typed `int`, `int64`, `Int`, `num`, `num64` or `Num`, and stores
  into a variable of such a type declared outside the loop;
- `next` and `last` without a label;
- a C-style `loop` inside another loop, `!`, and a constant condition (`loop { ... }`).

Instructions per iteration of `for 1..$n -> $i { ... }`:

| body | before | now |
| --- | ---: | ---: |
| `my Int $m = $i + 1; $s += $m` | 4,645 | 31 |
| `my int $m = $i + 1; $s += $m` | 3,156 | 31 |
| `my Int $m; $m = $i; $s += $m` | 5,478 | 29 |
| `$s += $i` with `my Int $s` outside | 911 | 28 |
| `$s += $i` with `-> int $i` | 898 | 25 |
| `last if $i == -1; $s += $i` | 593 | 21 |
| `loop (my $j = 0; $j < 2; $j++) { $s += $j }` | 5,782 | 67 |

The loop of #12151, two million rounds of a `my int` and a `last`, went from 1.0-1.2 s to 0.004-0.007 s
(rakudo: 0.33-0.37 s).

A value of the wrong type still raises where it did, because such a loop is left to the interpreter.
So is a loop that may read a `my Int $m;` before it is assigned.
