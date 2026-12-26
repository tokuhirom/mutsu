use v6;
use Test;

# `sort`, `min`, `max` and `minmax` order objects by `cmp`, which reads the
# `Str`, `Stringy` or `Bridge` of their class.

plan 27;

class V { has $.n; method Str { "v$.n" } }
my @v = (3, 1, 2).map({ V.new(n => $_) });

is @v.max.n, 3, '.max of objects with a Str';
is @v.min.n, 1, '.min';
is max(@v).n, 3, 'max(@v)';
is min(@v).n, 1, 'min(@v)';
is ([max] @v).n, 3, '[max]';
is ([min] @v).n, 1, '[min]';
is ([\max] @v[1, 0, 2])>>.n, (1, 3, 3), '[\max]';
is (.min.n, .max.n), (1, 3), '.minmax' given @v.minmax;
is (.min.n, .max.n), (1, 3), '[minmax]' given [minmax] @v;
is (.min.n, .max.n), (1, 3), 'infix minmax' given @v[0] minmax @v[1];
is-deeply @v.max(:k), (0,), '.max(:k)';
is-deeply @v.min(:k), (1,), '.min(:k)';

is-deeply (3, 1, 2).sort({ V.new(n => $_) }), (1, 2, 3).Seq, 'sort by such a key';
is-deeply (3, 1, 2).sort({ V.new(n => $_) }, :k), (1, 2, 0).Seq, 'sort by such a key, :k';
is (3, 1, 2).max({ V.new(n => $_) }), 3, 'max by such a key';

is ([@v[0],] cmp [@v[1],]), More, 'cmp of lists of objects';
is @v.map({ [$_,] }).sort.map(*[0].n), (1, 2, 3), 'sort of lists of objects';
is @v.map({ a => $_ }).max.value.n, 3, '.max of pairs of objects';

my %h{V};
%h{V.new(n => $_)} = $_ for 3, 1, 2;
is %h.max.value, 3, '.max of a hash with object keys';

class R does Real { has $.n; method Bridge { $.n.Num } }
my @r = (3, 1, 2).map({ R.new(n => $_) });
is (@r.max.n, @r.min.n), (3, 1), '.max and .min of Reals';
is @r.sort.map(*.n), (1, 2, 3), '.sort of Reals';
is (|@r, 2.5, 0).min, 0, 'beside plain numbers';

class D { method Str { die 'no' } }
throws-like { (D.new, D.new).max }, X::AdHoc, message => 'no', 'what Str throws is thrown';

# An adverb asks for the extremal values of a Hash, not its pairs.
my %p = a => 5, b => 1;
is-deeply %p.max(:k), ('a',), '%h.max(:k)';
is-deeply %p.min(:kv), ('b', 1), '%h.min(:kv)';
is-deeply %p.max(-*, :k), ('b',), '%h.max(&by, :k) gives &by the values';
is-deeply %p.max({ $^x.value <=> $^y.value }), (a => 5), '%h.max with a comparator';
