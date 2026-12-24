# `also is TRAIT` works in every kind of package

`also is NAME(...)` in the body of a `module` or `package` was refused as an
undeclared routine `also`, and so was `also is rw` in a grammar; a role, module
or package did not run a trait handler declared as a lone
`sub trait_mod:<is>`. All of them now apply the trait as the header would.

The parser library also covers the last rows reported in #23182: the tree of
`class C { also is rec(1) }` keeps the `Statement::Also`, a class or grammar
with `will complain` has a tree, and `[ff] 1, 2` is read as a reduction with a
flip-flop (running it dies, as it does in rakudo).
