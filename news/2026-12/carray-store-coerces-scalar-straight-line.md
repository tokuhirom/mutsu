# A typed CArray store that coerces a core scalar skips the method frame

Storing a value into a typed `CArray` runs upstream NativeCall's
`ASSIGN-POS` multi. When the value is already the element's type (a `Num`
into `CArray[num64]`) the winner is `nqp::bindpos_n(self, nqp::unbox_i($pos),
nqp::unbox_n($value))`, a body of local reads and `nqp::` ops that the
straight-line lane runs without a method frame (#16215). Any other value --
a `Rat` parsed from JSON, an `Int`, a numeric `Str` -- wins the `Any:D`
candidate instead, whose body coerces it first: `nqp::unbox_n($value.Num)`.
That one method call kept the candidate out of the lane, so each such store
paid the whole method frame: env, routine frame, parameter binder.

The lane now also runs a body that makes no-argument method calls on its
parameters, when each such argument is an immutable core scalar (`Str`,
`Int`, `Num`, `Bool` or `Rat`, not an instance of a subclass) and the call is
answered by the env-pure native dispatch the `CallMethodMut` early lane
already uses: no wrapped method name, no user `^find_method`, no augmented
core method. Such a call has no effect but its result, so the lane computes
it on entry, before anything else runs, and the op takes that result; a call
that is not answered natively leaves the whole store on the general path. A
user class with its own `.Num`, or a subclass of `Rat`, still runs its own
method. `Rat` also joins the receivers of the `CallMethodMut` pure-native
early lane.

A `Rat` stored into `CArray[num64]` went from 49,303 to 30,025 instructions
per store (-39%). This is the `copy-to-carray` loop that
`Math::DistanceFunctions::Native` runs on every distance in the
Raku-Application-Benchmarks Find-clusters run (#21074).
