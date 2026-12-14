# Attribute declaration groups lower to a typed `Stmt::AttributeDeclGroup`

ADR-21128 slice 9. A statement modifier on an attribute declaration recognized the declaration
by a plain `SyntheticBlock` whose first statement is a `HasDecl`. The attribute lists
`has ($.a, $.b)` / `has Int $.a: has Str $.b`, and `has $!g //= 5`, now lower to
`Stmt::AttributeDeclGroup`, and the modifier lowering matches the variant.

The `for`-modifier split that runs a declaration once before the loop (`my $p *= $_ for @l`)
moves unchanged to `ast::modifier_decl_hoist`. The `synthetic-block-consumers` ratchet drops
from 34 to 27.
