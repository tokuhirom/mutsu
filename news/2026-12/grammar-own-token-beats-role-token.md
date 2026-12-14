# A grammar's own token wins over its role's again

```raku
role R { token a { 'x' } }
grammar G does R { token a { 'y' } }
say so G.subparse('y', :rule<a>);   # True (was False)
```

Since a composed role's body runs after the class body (#21526), a
`token`/`rule`/`regex` in the role body registered into the grammar after the
grammar's own token of the same name, and replaced it. The role's token is now
skipped when the grammar already declares one, as a role's method is. This
fixes EBNF::Grammar's `t/02-relaxed-ebnf-interpretation.t` and
`t/05-grammar-graph.t`, whose `Relaxed` grammar overrides its role's
`assign-symbol`, `terminator` and `non-terminal`. Closes #22156.
