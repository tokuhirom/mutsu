# Multi redispatch follows the declared types

`nextsame`, `nextwith`, `callsame` and `callwith` visit the candidates of a
multi sub or method from the narrowest declared types to the widest, whatever
order they were declared in. `nextwith` no longer skips `Cool` between `Int` and
`Any`, and `Real` comes before `Numeric`.

`.cando` finds the candidates for an itemized Capture, a class-level attribute
(`my Int $.x`) starts as the type object of its type instead of `Nil`, and
`has Int $.a is default(1.5)` throws `X::TypeCheck::Attribute::Default`.
