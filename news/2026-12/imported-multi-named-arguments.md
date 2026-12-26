# Imported multi subs called with named arguments take the short call path

A `multi sub` that a program imports from a module and calls with named
arguments, or whose chosen candidate has named parameters, now binds through the
same short path as a `multi` of the program itself:

```raku
use Math::Splines;
b-spline-basis($d, $i, $x, knots => @knots);
```

Imported candidates whose body calls other routines of their module take that
path too, with or without named arguments.

A `multi` declared in a method and called after the method returned now sees the
attributes of its object; `%!v<a>` in such a body read as `Nil`.
