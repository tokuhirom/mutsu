use Test;

plan 12;

my $x = 1;
my $y = 1;
ok \(any(1, 2)) === \(any(1, 2)), 'Junctions in Captures go by their contents';
nok \(any(1, 2)) === \(any(1, 3)), 'other eigenstates';
nok \(any(1, 2)) === \(any(2, 1)), 'another order';
nok \(any(1, 2)) === \(all(1, 2)), 'another kind';
ok \(:n(any(1, 2))) === \(:n(any(1, 2))), 'also as a named argument';
ok \(:n(1)) === \(:n($x)), 'a variable as a named argument goes by its value';
ok \(:n($y)) === \(:n($x)), 'also beside another variable';
nok \($y) === \($x), 'a positional variable is only itself';
nok \($x) === \(1), 'and no value';
ok \($x) === \($x), 'itself';
is set(\(any(1, 2)), \(any(1, 2)), \(:n($x)), \(:n(1))).elems, 2, 'as elements of a Set';
is (\(any(1, 2)), \(any(1, 2)), \(:n($x)), \(:n(1))).unique.elems, 2, 'and for .unique';
