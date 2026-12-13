use Test;

# `.^parameterize` passes its named arguments to the role, as `R[:k(v)]`
# does (#21608, Trait::Traced's `Container[*%rest]`). Checked against
# raku 2026.11.

plan 6;

my role C[*%rest] { method r { %rest.raku } }
is ([] but C.^parameterize(:x(1))).r, '{:x(1)}', 'slurpy named parameter';
is ([] but C[:y(2)]).r, '{:y(2)}', 'the postcircumfix form agrees';

my role D[$a, *%n] { method r { "$a " ~ %n.raku } }
is ([] but D.^parameterize(5, :z(3))).r, '5 {:z(3)}', 'positional and slurpy named';

my role E[:$k] { method r { $k } }
is ([] but E.^parameterize(:k(9))).r, 9, 'a named parameter';

my role P[$p] { method r { $p.raku } }
is ([] but P.^parameterize((a => 1))).r, ':a(1)', 'a positional Pair stays positional';

my role T[::X] { }
is T.^parameterize(Int).^name, 'T[Int]', 'a type argument still names the role';
