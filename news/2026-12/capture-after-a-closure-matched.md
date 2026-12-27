# `$0` and `$<k>` follow a match in a called closure

A block shares the `$/` of its routine in 6.d. After a call of a closure that
matched, `$/` was the new match, but `$0` and `$<name>` still read the one
before (#25026):

```raku
"abc" ~~ /(b)/;
my &f = { "xyz" ~~ /(x)/ };
f();
say $0;    # ｢x｣, was ｢b｣
```
