# `say` renders one argument after another

```raku
my $n = 0;
say (1..3).map({ $n++; $_ }), $n;   # (1 2 3)3; was (1 2 3)0
```

`say`, `put`, `print` and `note` read every variable among their arguments
before they rendered the first one. A variable is now read when its turn
comes, so it shows what a `.map` block, a `gather` or a user `.gist` or `.Str`
before it wrote (#24829).
