# "Did you mean" suggestions follow rakudo's heuristic

The suggestions mutsu offers for an undeclared variable, routine or type now come from a port of rakudo's own evaluator (`RakuAST::Resolver`'s `levenshtein`, `make_levenshtein_evaluator` and `levenshtein_candidate_heuristic`, #20056):

```raku
say $pritn;   # Variable '$pritn' is not declared. Did you mean '&print'?
say $nt;      # ... Did you mean any of these: 'Int', 'int'?
sya(1);       # sya used at line 1. Did you mean 'say'?
say $sya;     # ... Perhaps you forgot a 'sub' if this was intended to be part of a signature?
```

- **The distance is weighted.** A case-only difference costs 0.1, a sigil for another sigil 0.5, an inserted or dropped `-` or `_` 0.5, and swapping two adjacent characters 1. The total is divided by the length of the name looked for.
- **Three tiers.** A candidate is offered at up to 0.1, 0.2 or 0.35 of that length. A candidate whose length differs by 30% or more is not scored. At most five suggestions are kept, nearer tiers first.
- **Every name in scope is a candidate.** For a variable that includes the setting's routines (as `&print`) and types (`Int`), not only the declared variables. That is why `$pritn` finds `&print` while `$sya` (a swap in a three-letter name) finds nothing.
- **Routine lookups.** A routine name is looked up as `&name`, with rakudo's phaser list first. The suggestions drop the `&` again, and `length`, `bytes`, `break`, `skip` and `continue` add rakudo's pointers (`elems`, `last`, `next`, ...).
- **Type lookups.** A type name takes rakudo's newbie table (`Integer` → `Int`).

`src/runtime/rakudo_suggest.rs` holds the port. The previous rule (plain edit distance, at most `chars div 3`, sorted by distance) is gone. The `X::Undeclared` message is now wrapped as a whole at rakudo's width, the suggestions included.

The setting's name list is still smaller than rakudo's, so some suggestions are missing (`bar` → `bag`, `VAR`): #20079.
