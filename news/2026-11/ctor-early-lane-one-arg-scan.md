# The early constructor lanes scan their arguments once

`Class.new(named...)` answered from the top of `CallMethodMut`, by the default-constructor lane
or by a class's own `method new(*%_)` lane, first decides whether the call's arguments keep it in
the lane. The lanes used to ask five questions in five separate passes over the arguments: the
ctor lane's shape key (string-keyed Pairs, no Junction value), the `VarRef`/hllize probe, the
gather/consumed-`Seq` probe, the user-`new` gate's `Any` reading and the deferred-`Seq` probe.
Each pass viewed every argument again.

`src/vm/vm_ctor_arg_scan.rs` now answers all five from one view per argument. Once the shape
holds, the `VarRef`/hllize probe has nothing left to ask, because a `Pair` is never one of the
values it refuses. The `Any` reading's type lookup runs only for the shapes that need it: a type
object, an object, a mixin or a raw `VMArray`.
`light_arg_is_any` and the lanes now share `light_arg_any_needs_lookup` for that decision.
