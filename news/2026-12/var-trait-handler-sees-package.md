# A variable trait handler sees `$*PACKAGE`

Rakudo applies a `trait_mod:<is>` handler for a variable while the
declaration compiles, so the handler sees `$*PACKAGE` as the package the
declaration is in: `GLOBAL` at the top level, the class in a method body.
mutsu applies the handler from its trait op, where `$*PACKAGE` was not
bound, so the handler got a `Failure`. Trait::Traced's variable header,
`my $foo (GLOBAL)`, rendered as `my $foo (Failure)`.

The trait op now binds `$*PACKAGE` to the current package while a user
handler runs, as the method and attribute trait paths already did.
