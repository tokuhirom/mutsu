# A paren-less `.&sub` continues an interpolated method chain

Inside a double-quoted string, `"$v.&p.subst('a', 'b')"` now calls `&p` on
`$v` and `.subst` on its result, as rakudo does. The interpolation parser
used to stop at a paren-less `.&p` and leave the rest of the chain to apply
to the code object. A paren-less `.&p` is now a pending link of the chain,
like a paren-less `.method`: a later parenthesized call commits it, and
without one it stays literal text. Trait::Traced renders every trace footer
this way (#21332).
