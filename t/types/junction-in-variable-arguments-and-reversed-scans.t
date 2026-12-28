use Test;

# A Junction that a variable holds is threaded over like a literal one, and
# the metaoperators and `...` read operands of mixed types as Rakudo does
# (#25240).

plan 4;

subtest 'a junction in a variable is threaded over by a sub' => {
    my $j = any(1, 2);
    sub plain($x) { $x + 1 }
    sub typed(Int $x) { $x + 1 }
    sub both($x, $y) { $x ~ $y }
    sub keeps(Mu $x) { $x.^name }
    is-deeply plain($j).gist, 'any(2, 3)', 'an untyped parameter';
    is-deeply typed($j).gist, 'any(2, 3)', 'an Int parameter';
    is-deeply both($j, 3).gist, 'any(13, 23)', 'one of two arguments';
    is keeps($j), 'Junction', 'a Mu parameter takes the junction itself';
    sub outer($x) { plain($x) }
    is-deeply outer($j).gist, 'any(2, 3)', 'through another sub';
    sub raw($x is raw) { $x }
    raw($j);
    is $j.gist, 'any(1, 2)', 'the variable keeps its junction';
}

subtest 'a reversed scan' => {
    is-deeply ([\R-] 1, 2, 3).List, (3, 1, 0).List, '[\R-]';
    is-deeply ([\R~] <a b c>).List, ('c', 'cb', 'cba'), '[\R~]';
    is-deeply ([\R=>] 1, 2).List, (1, 2 => 1), 'a right-associative operator';
}

is ((1, 2) »but« (True, 'x'))[1].Str, 'x', 'a hyper of but mixes in';

subtest 'a sequence towards an end of another type' => {
    is-deeply ('z' ... Int).head(3).List, ('z', 'y', 'x'), 'text towards a type object goes down';
    is-deeply (1 ... '3').List, (1, 2, 3), 'a number towards text';
}
