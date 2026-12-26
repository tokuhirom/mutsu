# The candidate `is default` chose stands alone

`is default` decides between `multi` candidates that tie. The ones it won
against stayed in the chain, so `nextsame`, `callsame`, `callwith` and
`nextcallee` went to them. They now go past them, for subs and methods:

```raku
multi f(Int $n) is default { nextsame }
multi f(Int $n) { 2 }
multi f(Any $n) { 9 }
say f(3);    # 9, was 2
```

A candidate with a condition of its own (a `where`, a subset, a literal, a
named parameter) does not tie that way and is still tried.
