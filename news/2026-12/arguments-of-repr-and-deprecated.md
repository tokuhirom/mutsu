# The arguments of `is repr`, `is DEPRECATED` and of a composed role run at compile time

Three kinds of arguments in a declaration were skipped, or ran too late:

- `class A is repr("CPoin" ~ "ter") { }` computes the name of the representation.
  A computed name that no representation has is refused.
- `is DEPRECATED(...)` on a class or an attribute evaluates its argument, and
  `is DEPRECATED()` deprecates nothing.
- An exception in the argument of a role (`class C does R[f()] { }`) is a compile
  error that points at the role.

A `my class` or `my grammar` that code ahead of its declaration uses now closes
over the variables of the first entry into its scope, as in Rakudo:

```raku
sub entered($w) {
    my $x = made();
    my class C { method m { $w } }
    sub made { C.new.m }
    $x
}
say entered(8);  # 8, was (Any)
```
