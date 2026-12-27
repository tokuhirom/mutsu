# The type of a declaration parameterizes its container class

`my Str %h is SetHash` used to die with "Type check failed in binding". It is a
`SetHash[Str]` now, whose elements are checked, and so are the other `QuantHash`
classes. `my %h{Int} is M` of a `class M is Hash` is an `M[Any,Int]` that keeps
its `Int` keys, and `my %h{Int} is Hash[Int]` holds any value under `Int` keys.
Attributes (`has Str %.h is SetHash`) follow the same rules, in roles too.

A class that takes no type is refused, as in Rakudo: `my Int %h is Map`,
`my %h{Int} is SetHash`.

`$obj.list[0] = "x"` checks the element type when the attribute holds an object
of a typed `Array` or `Hash` subclass.
