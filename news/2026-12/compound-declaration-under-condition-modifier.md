# A compound declaration under `if` declares the variable whatever the condition

`my $y += 1 if 0; say $y` now prints `(Any)`, as rakudo does; it printed `Nil`. A compound
declaration under `if`, `unless`, `with` or `without` declares the variable unconditionally and
gates only the assignment, the way `my $x = 1 if COND` already did.

The same split fixes the declaration under `if` inside `for`: `my $y += $_ if $_ > 1 for 1..4`
gives 9, not 4. The compound declaration lowers to a typed `Stmt::DeclCompoundGroup`
(ADR-21128 §6.10), which the statement-modifier split recognizes.
