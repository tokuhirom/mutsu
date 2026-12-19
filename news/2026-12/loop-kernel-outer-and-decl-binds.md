# `$t := $w` of an outer variable and `my $x := $u` in loops run once per kernel run

ADR-9291 K8 (D11). A bind of a scalar the routine does not own (`$t := $w`,
`$w` a mainline or enclosing `my`) now fuses into
`BindLocalScalar { lex_free: true }`: the routine's finalize gives `$w` its
`GetLexFree` slot, and the op seats the binding that slot holds for the call
in the target directly, falling back to the by-name read and wrap when the
slot is empty, a guard fails, or the outer cell carries a type constraint.
A loop kernel runs that bind, and a body's `my $x := $u` statement (through
`try_fused_scalar_alias_bind_decl`), once per run under D7's bind rule.

§1.2 rows (release, ns per iteration, rakudo 1.9): `$t := $w` 1,735 -> 0.9-1.9,
`my $x := $u` 120 -> 0.9.
