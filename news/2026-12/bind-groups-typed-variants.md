# A binding declaration lowers to a typed `Stmt::BindGroup`

ADR-21128 slice 3. A declaration that binds (`my @a := @b`, `my $x := @a[0]`, a pointy or
destructured parameter that aliases its source) used to lower to a plain `SyntheticBlock`. A
consumer that needed to know it was looking at a bind found out by scanning the block for a
`VarDecl` marked `bound`. `my $x := 5` was recognized by a different shape: a `MarkReadonly`
first, then a scalar bind.

Both are now typed. `Stmt::BindGroup` is built only by `ast::var_marks::bind_group`, which every
producer calls. `Stmt::ReadonlyBindGroup` is built only by `bind_decl::expand`. The class and role
body plans, the given/with parameter lookup, the expression-position compiler arms, the phaser
flattening and the statement-modifier rebind match the variant instead of the shape. The two shape
readers are deleted.

A temporary tripwire ran over every `t/` file and the whitelisted roast. It found three producers
the first pass had missed, and they now build the variant too. The `synthetic-block-consumers`
ratchet drops from 61 to 51.
