# A type object stored through a native attribute's accessor dies

`$obj.i = Any` into a `has int32 $.i is rw` died with
`X::TypeCheck::Assignment` instead of rakudo's
`Cannot unbox a type object (Any) to int.`, and `Nil` was taken silently.
On a `repr('CStruct')` class the store was not checked at all and wrote `0`
into the field. Both accessor paths now give the same unbox refusal that
`$!i = Any` and `my int32 $x = Any` already gave (#21753).

Trait::Enum rejects a bad enum name this way (`self.field = Enum::{'bad'}`,
which is `Any`), so its last failing test now passes.
