# An inner block's same-named `my` no longer drops the outer variable's type

`my int $n = 1; if 1 { my $n = 'x' }; $n = 'y'` was accepted: the inner
block's untyped `my $n` removed the type record of the enclosing `my int $n`,
and the record did not come back when the block ended. Every later store into
the outer native `int`, `num` or `str` then went unchecked. A typed inner
shadow (`if 1 { my Int $n }`) leaked its constraint onto an untyped outer `$n`
in the same way (#21717).

An `if`/`else` branch or bare block no longer folds the type-record write or
removal of a name it declares back into the enclosing env. A loop body's
shadow restore now saves the shadowed variable's type record along with its
value and puts both back when the loop exits.
