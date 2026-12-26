# A variable bound to an element that does not exist yet keeps naming it

`my $val := %h<X>` names an element that the first write makes. Handing `$val`
on lost it: an `is rw` parameter, an `is rw` return and an `AT-KEY` that ends
in such a call wrote to nothing (#24468). PDF's `t/00-helloworld.t` needs this,
and the bugs behind it, and passes now:

- a multi candidate with an `is rw` parameter takes a missing element, and a
  `where` or subset that calls a method no longer makes the winner's `is rw`
  parameter lose the caller's variable;
- `method id is rw { $!id //= "a" but Role }` hands out the attribute;
- the types a class body declares are found when the class has a stub
  (`my class C {...}`) before it, and a `my subset` in a class that a routine
  declares matches;
- an enum value as a `where`, `.grep` or `.first` matcher matches its number;
- `my UInt() $x = "5"` works.

The mainline's `$_` also keeps a value that a block assigned first:
`{ $_ = 5 }; say $_` (#24469).
