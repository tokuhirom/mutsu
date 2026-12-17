# Storing a typed `CArray` element and `CArray[T].new` run without NativeCall's methods

`$c[$i] = $v` on a `CArray` of a native number, integer or `Str` ran the
typed role's `ASSIGN-POS` through the general element-store path, and
`CArray[num64].new` went through general method dispatch on a parameterized
type object. Both bodies are one `nqp::` op (`nqp::bindpos_*`,
`nqp::create`).

When the array's class takes `ASSIGN-POS` (or `new`) only from the pinned
`NativeCall/Types.rakumod`, the index is an `Int`, and the value already has
the element's type (an `Int` for an integer array, a `Num` for a number
array, anything for a `Str` or pointer array), the VM now runs that op
directly (ADR-22471 amendment 1). A value that needs a coercion, a subclass
with its own `ASSIGN-POS` or `new`, and `new` with arguments take the
methods. `MUTSU_NATIVECALL_INTRINSICS=0` turns it off.

Measured with callgrind: a store 22,000 to 8,000 instructions, `CArray[Str].new`
67,000 to 26,000. Raku-Application-Benchmarks: Trie-creation-native 31.6 s to
16.0 s and Find-clusters 54 s to 38 s with all three NativeCall intrinsics on,
against off.
