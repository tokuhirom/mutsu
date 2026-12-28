# The arguments of a declaration's type are values, or refused

`my P[<a b>] $v`, `my P[1e3] $v` and `my P[(a => 1, 2)] $v` handed the role the
source text of the argument. It is the value now, as in Rakudo:

```raku
role P[$a] { method a { $a } }
my P[<a b>] $v;
say $v.a.raku;  # $("a", "b"), was <a b>
```

An argument that has to be computed (`my P[1 + 2] $v`, `P[-1]`, `P[[1, 2]]`) is
the compile error "Cannot do compile time parameterization with these args".

Also:

- `is repr(...)` takes a constant, a call or any quote, and refuses an argument
  that is no string.
- What the argument of `is DEPRECATED(...)` on a sub or a method dies of is a
  compile error that points at the routine.
- `method m is DEPRECATED("") { }` no longer fails to compile.
