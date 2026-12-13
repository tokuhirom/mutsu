# A module's value-position `BEGIN` runs at its parse

`my $x = BEGIN EXPR` in a module waited for the module's prologue on every
load: the parse ran value-position `BEGIN`s only for the program
(`installs_at_parse` was the program's alone). Every later `BEGIN` and `use`
of the module was then held in the prologue behind it too.

It now runs at the module's parse, in source order, as rakudo runs it at the
module's compile (ADR-21056 M1); the cached tree replays its value. One whose
effect the entry cannot record (`my str @hex = BEGIN (^256)>>.fmt("%02x")`, in
OpenSSL's `Digest.rakumod`) keeps the phaser as written beside its replay in
the expression's place (`Expr::PhaserExpr` holding `Stmt::BeginRanAtParse`,
amendment A2), so a load from the cached tree runs it again, and a later
`BEGIN` runs only at the compile.

Two things the module's parse did not have yet came with it. The parse-time
compile of a `BEGIN` now gets the module's distribution, so
`BEGIN $?DISTRIBUTION.meta<version>` (zef's `--version`) reads its
`META6.json` instead of `Nil`. And `constant TAGS = |(:a, :b)` keeps naming
export tags for `is export(TAGS)` when the parse ran its initializer: the tags
are read from the colon pairs as written, before the value takes their place.
That one was already wrong in a program.
