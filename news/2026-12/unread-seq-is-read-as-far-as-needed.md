# More readers of an unread Seq read only what they need

```raku
my ($a, $b) = gather { my $i = 0; loop { take $i++ } };  # ended never
my $head = (1..5).map({ print $_; $_ }).head(2);         # prints nothing yet
my $s = (1, 2, 3).map(* + 1);
say $s xx 2;                                             # ((2 3 4) (2 3 4)); was (() ())
```

A `.map`, a `.grep` or a `gather` that nothing has read yet used to run to its
end when `.head($n)`, `.tail`, `.rotate`, `[\+]` or a list assignment took it.
Each of these now reads it as far as Rakudo does: `.head($n)` and `.tail($n)`
nothing until their result is read, `.rotate($n)` and `.head(*-$n)` the first
`$n` elements, `[\+]` one, and `my ($a, $b) = ...` one element for each
variable (#24307).
