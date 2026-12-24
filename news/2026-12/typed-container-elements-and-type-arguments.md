# Typed containers: `[0]` over an element, coercing binds, refused type arguments

A chained `[0]` over a defined scalar element now stores through the element of
a typed `Array`/`Hash` too (`my Int %h = a => 1; %h<a>[0] = 3`), with the type
check of a direct store; it used to die with "Cannot modify an immutable Int".
Over a `List` or `Map` it is refused instead of changing the value. `:=` into an
element of a coercion type (`my Int() @a; @a[0] := "4"`) binds the converted
value. `my List[Int] $a` is a compile error (`X::NotParametric`), and so is a
smiley written after the type arguments (`my Array[Int]:D $a`). A syntax error
inside `sub (...)`, a call's arguments or an assignment keeps its exception type.
