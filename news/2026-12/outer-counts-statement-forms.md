# `OUTER::` counts the scopes that Raku counts

A statement modifier opens no scope, and a thunk does. `$OUTER::x` now follows
that in `return $OUTER::x if …`, on the left side of `xx`, in a parameter
default, and in a phaser over a bare statement (#24254):

```raku
my $x = 3;
sub f { my $x = 4; return $OUTER::x if 1 }
say f;                                         # 3, was 4
{ my $x = 5; LEAVE say $OUTER::x }             # 5, was 3
```

The keys and the type of an enum are found through `OUTER::<a>`, `OUTERS::<a>`,
`UNIT::<a>`, `OUTER::a` and `OUTER::E::a`. `OUR::.keys` no longer lists types
declared with `my`.
