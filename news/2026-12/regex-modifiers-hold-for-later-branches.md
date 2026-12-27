# A regex modifier holds for the branches after it

`:i`, `:m`, `:s` and `:r` written in one branch of a regex hold to the end of the
group, also over the `|`, `||`, `&` and `&&` that follow, as in Rakudo:

```raku
say 'BAZ' ~~ / foo | :i x | baz /;     # ｢BAZ｣, was Nil
say 'BAZ' ~~ / ( :i foo | baz ) /;     # ｢BAZ｣, was Nil
say 'BAZ' ~~ m:i/ x | :!i x | baz /;   # Nil, was ｢BAZ｣
```

From 6.e on, a regex or a branch of nothing but modifiers (`/ :i | foo /`) is a
compile-time error, `X::Syntax::Regex::SolitaryModifier`, as in Rakudo 2026.12.
Earlier revisions still take it as the empty match.

`EVAL $code, context => …`, and `throws-like` with a string, compile the code
under the language revision of the unit the context is from.
