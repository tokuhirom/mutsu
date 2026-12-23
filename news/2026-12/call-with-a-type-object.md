# Calling a type with a type object coerces it

- `my $a; Int($a)` is `0` with a warning, and `my $t = Foo; Foo($t)` is `Foo`.
  Both answered the coercion type `Int(Any)`, which only a written type name
  (`Int(Any)`) names now (#23323).
- `Foo($x)` dies with `X::Coerce::Impossible` when `COERCE`, `new` or the
  value's own method answers something that is not a `Foo`. So do `Int($obj)`
  and a `Foo()` parameter, with rakudo's message (#23323).
- An exception thrown by `COERCE` is no longer hidden by a fallback to `new`
  (#23323).
- `Int(1, :a)` and `Hash(:a)` refuse the named argument (#23323).
- `Int(3, 4)` coerces the List of its arguments, so it is `2` (#23323).
- A type and a routine of one name imported together (`enum Day is export; sub
  Day is export`) are told apart: `Day` and `Day(0)` are the type, `&Day` the
  routine (#23323).
