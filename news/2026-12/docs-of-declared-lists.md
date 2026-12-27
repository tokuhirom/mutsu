# Declarator comments on declared lists and parameters

`#|` and `#=` document the variables of `my ($a, $b)` and `has ($.a, $.b)`, the
parameters of an anonymous block or sub, and those of a sub-signature. Their
`WHEREFORE` in `$=pod` is the parameter itself. A comment ahead of
`my $c where { ... }` documents the block, as in rakudo.

`(my ($x, $y)) = 1, 2` declares and assigns the two variables. It was refused
because `$y` "is not declared".

An undeclared variable inside a block is reported ahead of a syntax error later
in that block. Mistakes in a signature are named: `sub f(5 6)` has two type
constraints, `-> $y, -> $x { }` a malformed parameter, `-> -> $x { }` no block.

`:(\a) := \(4)` binds the term `a` that is declared around it, as `:($a) := \(4)`
does for a scalar.
