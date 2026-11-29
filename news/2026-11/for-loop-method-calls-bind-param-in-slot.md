# A `for` loop that calls methods binds its parameter in its slot only

A `for ... -> $p` loop binds `$p` only in its own hidden slot when the body
cannot observe how it is bound (`param_slot_only`). A body that called any
method or sub failed that check, so nearly every loop in an object-oriented
program paid, per item, an env binding by name, a readonly mark and the
general per-item driver. All four loops of `bench-class` were such loops.

The check now admits method and sub calls for a named parameter (#19625).
The parameter's readonly-ness is a property of its slot
(`BindingFlags::readonly_loop_param`), not of the env mark, and a method
call on the parameter is compiled with a plain value receiver. So
`$w.subst-mutate(...)` on a readonly loop parameter now dies with rakudo's
`X::Multi::NoMatch` ("require mutable arguments"). Before, mutsu silently
mutated the value. `.VAR`, `EVAL`, `callframe`, dynamic and qualified
method names, and the bare parameter passed as an argument still keep the
by-name binding.

A loop of that shape also binds each item through a lane whose decisions
are settled once per loop (`SlotOnlyBind`), instead of going through the
general driver's dozen per-item checks.

Callgrind, per iteration, body `$c += $s.chars`:

| loop | before | after |
| --- | ---: | ---: |
| `for 1..4000 -> $a` | 1,966 | 1,800 |
| `for @a -> $a` | 2,749 | 1,987 |
| `for @a -> $a { $c += $a.d }` (user method) | 3,987 | 3,038 |

With `BENCH_DET=1`, bench-class went from 166.7M to 161.3M instructions (-3.2%). method-call is unchanged: its loop body never named the parameter.
