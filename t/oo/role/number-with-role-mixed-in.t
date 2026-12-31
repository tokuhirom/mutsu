use Test;

# A number with a role mixed in, or an allomorph (what a command-line argument
# is), computes with its number.

plan 43;

role R { }

sub negated($x) { -$x }

is-deeply negated(1.5 but R) == -1.5, True, 'minus of a Rat with a role';
is -(2 but R), -2, 'minus of an Int with a role';
is -(1e3 but R), -1000, 'minus of a Num with a role';
is -(1+2i but R), -1-2i, 'minus of a Complex with a role';
is -("2.5" but R), -2.5, 'minus of a numeric string with a role';
throws-like { -("ab" but R) }, X::Str::Numeric, 'minus of a non-numeric string with a role';
is -<3>, -3, 'minus of an IntStr';
is -<1e3>, -1000, 'minus of a NumStr';

is sqrt(4 but R), 2, 'sqrt';
is sqrt("4" but R), 2, 'sqrt of a string with a role';
is floor(1.5 but R), 1, 'floor';
is ceiling(1.5 but R), 2, 'ceiling';
is round(1.5 but R), 2, 'round';
is truncate(1.5 but R), 1, 'truncate';
is abs(-1.5 but R), 1.5, 'abs';
is-approx exp(1 but R), e, 'exp';

is ((5 but R)...8), (5, 6, 7, 8), 'a sequence from a number with a role';
is (2, 4 ... (8 but R)), (2, 4, 6, 8), 'a sequence up to a number with a role';
is ((1.5 but R)...4), (1.5, 2.5, 3.5), 'a sequence from a Rat with a role';
is ((1.5 but R)...^3.5), (1.5, 2.5), 'a sequence from a Rat with a role up to its excluded end';
is ((3.5 but R)...1), (3.5, 2.5, 1.5), 'a sequence down from a Rat with a role';

is ((1 but R)..3).List, (1, 2, 3), 'a range from a number with a role';
is (1..(3 but R)).elems, 3, 'a range to a number with a role';
does-ok ((1 but R)..3).min, R, 'the range keeps its written end';
is (0..5)[(1 but R)..(3 but R)], (1, 2, 3), 'a slice by a range of numbers with roles';
is <a b c>[1 but R], 'b', 'a subscript';
is <a b c>[1.5 but R], 'b', 'a fractional subscript';
is (1..10)[1.5 but R], 2, 'a fractional subscript of a range';

for <2>, 2 but R -> $n {
    my $what = $n.^name.subst(/'+' .*/, ' with a role');
    is (1, 2, 3).head($n), (1, 2), "List.head($what)";
    is [1, 2, 3].head($n), (1, 2), "Array.head($what)";
    is (1..3).head($n), (1, 2), "Range.head($what)";
    is (1, 2, 3).Seq.head($n), (1, 2), "Seq.head($what)";
    is (1, 2, 3).batch($n), ((1, 2), (3,)), "List.batch($what)";
    is (1, 2, 3).pick($n).elems, 2, "List.pick($what)";
    is (1, 2, 3).roll($n).elems, 2, "List.roll($what)";
}

is {a => 1, b => 2}.head(<1>).elems, 1, 'Hash.head of an IntStr';
