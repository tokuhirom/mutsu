# `$OUTER::x` in a `.map` block

The block of a `.map`, `.grep` or `.first` now sees the scopes it was written
in, so `$OUTER::x`, `$UNIT::x` and `@OUTER::x.push` work there (#24539):

```raku
my $x = 3;
say (1..2).map({ my $x = 4; $OUTER::x });   # (3 3), was (Nil Nil)
```

A block that names `&?BLOCK` or declares a sub writes the element through `$_`
in every spelling (`$_ += 3`, `.=succ`, a write before `next`), in `.grep` as in
`.map`. `%OUTER::h<k>++` and `%OUTER::h<k>:delete` reach the outer container
past an inner variable of the same name.
