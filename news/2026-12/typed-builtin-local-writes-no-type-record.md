# A builtin-typed local no longer writes a type record per declaration

A typed scalar declaration whose type the compiler baked into the code (a
plain builtin such as `my Int $i` or `my Str $s`, declared once in its
routine) no longer writes the name-keyed `__mutsu_type::` record on every
execution (ADR-21148 stage 2). Its stores read the type from the code, and
every point where its container escapes the slot (an `is rw` or raw argument,
a `:=` alias, a closure capture, a method's `|c` capture, `.VAR`) seeds the
cell it makes from the slot instead of asking the name later. Atomic types,
user types and slots the code cannot bake keep the record.

`for ^200000 { my Int $i = $_; $s += $i }` runs 36% fewer instructions
(callgrind, 1.672G to 1.065G); `my int`/`my str` loops and bench-json-fast
are unchanged. Debug builds can check which by-name readers still rely on a
record with `MUTSU_ADR21148_CHECK=baked`. Refs #21148.
