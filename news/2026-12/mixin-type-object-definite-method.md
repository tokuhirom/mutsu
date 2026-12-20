# A mixin type object runs its class's `:D` method

`.elems` on a mixin type object (`C.^mixin(R)`, NativeCall's `CArray[num64]`)
answered 1 from the built-in `Any.elems` row, ahead of the
`method elems(::?CLASS:D:)` its class declares; rakudo runs the method, which
dies because the invocant is a type object. A method the base class declares
now takes the call on a mixin type object, as it does on the bare type object
(#22932).

The invocant concreteness error also named the method's declaring class as
the invocant's type. It now names the invocant's own type, as rakudo does:
`C+{R}`, `NativeCall::Types::CArray[num64]`, or a subclass.
