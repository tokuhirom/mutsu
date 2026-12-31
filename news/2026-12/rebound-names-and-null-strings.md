# A rebound inner variable gives its name back; a `str` holds a null string

A `:=` of an inner `my $x` wrote over the outer variable of that name when the
inner one was in a closure, a `once` body or a `do` block:

```raku
my $y = 20;
sub run {
    my $x = 1;
    (1..2).map({ if 1 { my $x; $x := $y; $x++ }; $x }).eager
}
say run;    # (1 1), was (Nil Nil)
```

A `once` body that declares variables is now a scope of its own, and the exit of
a `do` block takes back what a bind of its own variable recorded.

- `nqp::null_s` is a null string and not an empty one: a `str` variable,
  attribute, parameter or return value holds it, and `nqp::isnull_s` tells it
  from `""`. The `String::Utils` distribution relies on this.
- A localized statement modifier (`salir si $n == 3` with `use L10N::ES`) right
  behind `last`, `next` or `return` is read as the modifier.
