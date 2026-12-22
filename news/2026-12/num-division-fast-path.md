# `/` with a Num operand no longer takes the general path

`+`, `-` and `*` had a direct path for `Num` operands and for a `Num` mixed with an `Int`; `/`
had only the small-`Rat` one. Every `$x / 3e0` therefore went through the junction, user-candidate,
Range and numeric-bridge checks of the general path, about 2.9k instructions per division, also
from JIT code, whose `/` helper calls the same op.

`/` now answers `Num / Num`, `Num / Int` and `Int / Num` directly when the divisor is not zero, as
`*` does. A zero divisor (`0e0`, `-0e0`, `0`) and a user `infix:</>` keep the general path, so
the divide-by-zero error and user candidates behave as before.

`for ^$N { $s = $s + @a[0] * 1.5e0 - $s / 3e0 }`: 4,206 -> 1,895 instructions per iteration; under
`use NativeCall` 5,823 -> 3,277 (#22620).
