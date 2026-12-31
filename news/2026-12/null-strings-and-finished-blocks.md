# A finished inner block leaves the outer variable alone; string ops refuse a null string

A `once`, `if` or `try` block that rebinds its own `my $x` no longer writes to
the outer variable that the enclosing `$x` is bound to:

```raku
my $y = 20;
my $q = 40;
(1..2).map({ my $x := $q; once { my $x := $y }; { $x++ }; 1 }).eager;
say "$y $q";    # 20 42, was 21 41
```

- A routine declared `--> str` or `--> Str` returns `nqp::null_s` again.
- `nqp::chars`, `nqp::concat` and the other string ops refuse a null string
  with rakudo's message ("chars requires a concrete string, but got null").
- `nqp::list_s`, `nqp::push_s`, `nqp::shift_s` and `nqp::atpos_s` keep a null
  string.
- `nqp::null` is no string: a `Str` or `str` variable refuses it.
