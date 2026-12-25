# A declaration with a compound assignment is the variable it declares

`(my $n += 3)++`, `f(my $n //= 3)` with an `is rw` parameter, `my $r := (my $n ~= 'a')`
and `(my $s //= 'a') ~~ s/a/b/` now reach `$n` itself; they worked on a copy or
died. The same holds for `(my $n := my $q = 3)++` and for an item of a list,
`($n = 3, 1)[0] = 5` (#23865).

`my $n += 3, 4` now has the precedence of `my $n = 3, 4`: one item is assigned and
the rest makes a list. A loose operator after it (`my $n += 0 or die`) is no longer
part of the assigned value.

A set operator reads a Pair that a variable in its list holds as a pair with its
weight: `my $p = :42foo; 1 (+) ($p,)` has 42 `foo`.
