# An unread Seq keeps the elements of an array that is assigned

```raku
my @f = 1, 2, 3;
my $q = @f.map({ $_ * 10 });
@f = 7, 8;
say $q;   # (10 20 30); was (70 80)
```

An assignment to a whole array gives it new storage in rakudo, and a Seq made
before it goes on reading the old one. mutsu did this for `.map(...).List`
(#23156); it now does for every Seq that reads an array lazily: `.map`,
`.grep`, `.kv`, `.pairs`, `.rotor`, `.batch`, `.flat`, `.Seq`, their
iterators, and a `for` loop over one (#23201). `undefine @f` and `@f.splice`
count as such an assignment, also for a plain `for @f`. Element stores and
`push` are still seen, and a native array is refilled in place as in rakudo.
