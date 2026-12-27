# A sub in a class or role body reads the variables around the declaration

A `sub` in the body of a class or role looked up a variable of the surrounding
scope by name where it was called. After the block or routine that declares the
type had ended, it read `(Any)`, or a variable of the caller that happened to
have the same name:

```raku
{ my $x = 5; class C { sub get { $x }; method m { get } } }
{ my $x = 6; say C.m }    # 5; was 6
```

It now keeps the variables of its declaration, as methods do (#24964).
