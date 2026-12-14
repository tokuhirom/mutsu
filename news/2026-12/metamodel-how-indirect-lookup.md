# `::("Metamodel::CoercionHOW")` finds the metamodel class

An indirect name found only the metamodel HOWs on the compound-type list
(`ClassHOW`, `EnumHOW`, ...). `::("Metamodel::CoercionHOW")`, `DefiniteHOW`,
`NativeHOW` and the metaroles answered a Failure, even though the literal
`Metamodel::CoercionHOW` worked. Every core metamodel class and role now
resolves under its `Metamodel::X` alias, as in rakudo. Getopt::Long checks a
`Foo(Str)` option's type against `::("Metamodel::CoercionHOW")`. With this
and the `enum_from_value` fix, its `t/basic.rakutest` passes 45/45, like raku.
