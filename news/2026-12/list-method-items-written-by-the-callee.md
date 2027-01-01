# `f(@a.unique)` hands the elements of `@a` to the routine

A routine or a method that writes the items of its list parameter now writes
the elements of the caller's array when the argument is `@a.unique`,
`@a.rotate`, `@a.squish`, `@a.rotor(2)`, `reverse(@a)` and the like, as it
already did for `@a.reverse` and `@a.grep(...)`:

```raku
sub f(@p) { @p[0]++ }
my @a = 1, 2, 3;
f(@a.rotate);
say @a;     # [1 3 3]; was: Cannot resolve caller postfix:<++>(Int:D)
```

`my $r; $r<a b> = 1, 2` now holds the new hash as one item, as `$r<a> = 1`
did: `$r.raku` is `${:a(1), :b(2)}`.

A slice that names no element (`$r[()] = 7, 8`), and an endless one
(`$r[0..*] = 7, 8`), leave an undefined `$r` undefined. The value of
`$r<a b> = Nil, 5` holds `Any` for the first element.

`my $r = @a.sort` and `for @a.unique { ... }` call the method of an
`augment class Array` that the same file contains; they ran the built-in one.
