# `.elems` on a `CArray` skips the method frame

ADR-22471 amendment 2 (D7): when the `elems` an argument-less `.elems`
reaches on a concrete `CArray` instance is the candidate the pinned
`NativeCall/Types.rakumod` declares (`method elems(::?CLASS:D:) {
nqp::elems(self) }`), the call site runs the `nqp::elems` op on the receiver
directly, for both `$c.elems` on a variable (`CallMethodMut`) and on any other
expression (`CallMethod`). It is the same op with the same operand, so the
answer is the method's. A subclass that declares its own `elems`, or a class
whose `elems` comes from anywhere else, keeps the method dispatch; the check
is remembered per class for the registry write generation.
`MUTSU_NATIVECALL_INTRINSICS=0` turns it off, and
`t/nativecall/carray-elems-intrinsic-parity.t` runs the same program both
ways and compares.
