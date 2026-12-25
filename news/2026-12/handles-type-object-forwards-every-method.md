# `handles TypeObject` forwards every method of the type

```raku
class A { has $.a handles Str }
say A.new(a => "x").uc;      # X (was: No such method 'uc' for invocant of type 'A')
```

`handles` with a type made one forwarding method for each method the type itself declares, and
none for a built-in type (#23907). As in Rakudo it is now asked when a call finds no method: if
the type can do the method, the call goes to the attribute. So inherited and built-in methods are
forwarded, a method the class, a parent or `Any` has wins, `.can` does not see the forwarded
ones, and a `FALLBACK` gets only the names the type does not have.

- `handles IO::Path` and `handles (Str, "foo")` work, and `method foo handles Str { … }` too.
- `handles <D>` names the method `D`, also when a class `D` exists.
- A name the class already has a method or an accessor of is refused:
  `Package 'A' already has a method 'uc' (did you mean to declare a multi method?)`.
