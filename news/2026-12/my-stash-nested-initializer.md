# A block nested in a declaration's initializer has its own `MY::`

While `my @x = ...` runs its initializer, the declaring scope's pad already holds
`@x`, so a direct `MY::.keys` there lists it (#15607). The `MY::` of a block nested
in that initializer (`my @after = do { MY::.keys }`) is the block's own pad, and
mutsu listed the outer declaration in it too. The in-flight declaration now
remembers which scope declares it, and only that scope's `MY::` lists it (#20875).

Termbox's `t/imports.t` "Plain use only imports Termbox package" check, which
diffs `MY::.keys` before and inside `do { use Termbox; MY::.keys }`, now matches
raku.
