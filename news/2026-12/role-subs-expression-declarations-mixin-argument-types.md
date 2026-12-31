# Role subs beside class subs, `my` in an expression, argument types of mixin methods

- A role that a class gets through another role calls the subs of its own body, also when the class declares a sub of
  the same name (`role Q does R { }; class A does Q { sub h { ... } }`). Those subs see the arguments the role was given:
  `role V does W['x']` left `W`'s parameter undefined in them (#25792).
- `if (my $x = "a") { ... }`, `say (my $x = "a")` and other declarations inside an expression are no longer checked
  against the type of an enclosing `my Int $x`.
- `(5 but R).m("a")` with `method m(Int $x) { $x }` in `R` refuses the argument. A body that only gives an argument or a
  constant back ran without the check.

All three are in 2.1.0 as well.
