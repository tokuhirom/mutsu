# In 6.e a block has its own `$/`

Under `use v6.e.PREVIEW` every block now has a `$/` of its own, as in Rakudo.
It starts as `$_` when that is a `Match`, otherwise as the `$/` around the
block, and a match inside no longer changes the outer one:

```raku
use v6.e.PREVIEW;
"abc" ~~ /(b)/;
if 1 { "xyz" ~~ /(x)/ }
say ~$0;                                   # b
say "ab".match(/(\w)/, :g).map({ ~$0 });   # (a b)
```

`.match`, `.subst` and `.subst-mutate` leave the caller's `$/` alone there.
Earlier revisions keep one `$/` per routine. In every revision a hyper call
(`>>.match`) no longer sets the caller's `$/` (#24984).
