# `$*SCOPE` and `$*MULTINESS` inside a trait handler

A `trait_mod:<is>` handler now sees the declaration's declarator as
`$*SCOPE` and a routine's multiness as `$*MULTINESS`, as Rakudo binds them
while it compiles the declaration (#20471). A variable reports `my`, `our` or
`state`. A routine reports `my`, `our` or `anon` when one was written and the
empty string for a bare `sub f`. Its multiness is `multi`, `proto` or empty.
A written `my` on a routine is now kept in the AST as `SubScope::WrittenMy`,
which every other consumer treats like the implicit lexical scope.

Trait::Traced builds its trace events from both variables, so before this
change every `my $x is traced` died with a type check failure on `$!scope`.
