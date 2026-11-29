# A method that builds a string runs as a kernel, without a frame

The method kernels (ADR-19315 §2 item 2) answered a planned slot-frame method
whose body is closed arithmetic without building a frame; a body that builds a
string the same way still paid the whole slot frame (~5k instructions) around a
few hundred instructions of joins. `vm_method_kernel_str` extends the kernel to
string bodies: plain `Str`/`Int`/`Num` constants, parameters, scalar
attributes, the receiver's or a parameter's generated accessors, and `~`
(`method describe() { $.name ~ " has " ~ $.legs ~ " legs" }`), plus a body
that just returns a constant string (`method bark() { "Woof!" }`).

Every value a string kernel reads must be plain -- a `Str`, `Int` or `Num`
through one container -- and `~` is infix `~`'s own plain-operand path
(`str_prim::concat`, with no user `infix:<~>` and no user `^find_method`).
Anything else (an undefined attribute whose join warns, a Junction, an object
with its own `.Str`, an overriding accessor the lane does not hold) bails
before changing anything, and the call runs on the slot frame as before.

On `benchmarks/bench-class.raku` (profiling build, callgrind): `$d.bark()`
5,816 → 2,674 instructions per loop iteration, `$d.describe()` → 5,182.
