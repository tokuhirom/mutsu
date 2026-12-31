use Test;

# #25753: differences found by chaining list, string and hash operations.

plan 46;

# A slice up to `*-1` of a Seq counts its elements.
is-deeply "abc".comb[0..^*-1].List, <a b>, 'a WhateverCode range on a Seq';
{
    my $x = "abc".comb[0..^*-1].List;
    is-deeply $x, $(<a b>), '... assigned to a scalar';
}

# The test of a conditional does not touch the operand beside it.
{
    my $c = True;
    throws-like { my $r = (1 div 0) + ($c ?? 1 !! 2); $r.Str }, X::Numeric::DivideByZero,
        'a Failure beside a conditional is still unhandled';
}

# Set operators read the values of a hash or of pairs as `.Bag` and `.Mix` do.
throws-like { %(a => "x") (+) bag(<a>) }, X::Str::Numeric, 'a weight that is no number';
is-deeply %(a => [1, 2]) (+) bag(<a>), bag(<a a a>), 'an array weighs its elements';
nok %(a => 2) (<=) bag(<a>), 'a hash beside a Bag has weights in (<=)';
ok bag(<a>) (<) %(a => [1, 2]), '... and in (<)';
ok %(a => 2) (<=) set(<a>), '... but not beside a Set';
throws-like { %(a => "x") (<=) bag(<a>) }, X::Str::Numeric, '... and must be numbers';

# A Range inside a list is its elements.
is-deeply ((1..3), 2).Bag, bag(1, 2, 2, 3), '.Bag of a nested Range';
is-deeply ((1..3), 2).Set, set(1, 2, 3), '.Set of a nested Range';
is-deeply ((1..3), 2).Mix, mix(1, 2, 2, 3), '.Mix of a nested Range';

# The keys of a plain hash are strings.
{
    my %h = (1, 2).Bag;
    is-deeply %h, %("1" => 1, "2" => 1), 'a hash assigned from a Bag';
    is-deeply %h.keys.sort.List, <1 2>».Str.List, '... has Str keys';
    state %s = (1, 2).Set;
    is-deeply %s.keys.sort.List, ("1", "2"), 'a state hash';
    my class A { has %.h }
    is-deeply A.new(h => (1, 2).Mix).h.keys.sort.List, ("1", "2"), 'an attribute';
    my %o{Int} = (1, 2).Bag;
    is-deeply %o.keys.sort.List, (1, 2), 'an object hash keeps the elements';
}

# `.toggle` answers a Seq that is not lazy.
is-deeply (1..3).toggle(* < 3) »~» 1, ("11", "21"), 'a hyper operator on .toggle';
is-deeply (1..3).toggle(* > 1) (|) (1,), set(1), 'a set operator on .toggle';
is ([\+] (1..3).toggle(* < 3)).elems, 2, 'a scan of .toggle';
is-deeply (my @ = (1..3).toggle(* < 3)), [1, 2], 'an anonymous array of .toggle';

is-deeply (my @ = Nil, 1), [Any, 1], 'Nil in an anonymous array is Any';

# What a scan hands out.
is ([\,] [1, [2, 3]]).raku, '((1,), (1, $[2, 3])).Seq', '[\,] keeps the items';
is ([\~] [[2, 3], 1]).raku, '($[2, 3], "2 31").Seq', '[\~] keeps the first item';
is-deeply ([\max] <b b>, <c c>), ("b", <c c>).Seq, '[\max] of lists starts with an extreme';
is-deeply (<b b>, <c c>).produce(&infix:<max>), ("b", <c c>).Seq, '... and .produce';

# A key is the value itself.
is ([1, [2, 3]] Z=> 1..2).raku, '(1 => 1, [2, 3] => 2).Seq', 'the keys of Z=>';
is ([[2, 3],] X=> 1).raku, '([2, 3] => 1,).Seq', 'the keys of X=>';
is [[2, 3],].Bag.keys.raku, '([2, 3],).Seq', 'the keys of a Bag';
is [[2, 3],].Set.keys.raku, '($[2, 3],).Seq', 'the keys of a Set';

# Of three or more operands a list or a hash is read as a Set first.
is-deeply infix:<(-)>({ a => 5 }, <c>, bag(<x>)), bag(<a>), '(-) of three does not weigh a hash';
is-deeply infix:<(-)>({ a => 'b' }, <c>, mix(<x>)), (a => 1, c => -1, x => -1).Mix, '... nor refuse a text in it';
is-deeply infix:<(|)>({ a => 'b' }, <c>, bag(<x>)), bag(<a c x>), 'so does (|)';
dies-ok { infix:<(+)>({ a => 'b' }, <c>, bag(<x>)) }, '(+) weighs it';
is-deeply infix:<(|)>(<c>, bag(<a b b>), { a => 2 }), (a => 2, b => 2, c => 1).Bag, '(|) weighs a hash behind a Bag';
is-deeply infix:<(|)>(<c>, { a => 2 }, bag(<a b b>)), (a => 1, b => 2, c => 1).Bag, '... and not before it';
is-deeply infix:<(^)>(bag(<a a a b>), { a => 2 }, bag(<c>)), (a => 2, b => 1, c => 1).Bag, '(^) never does';

# What is taken from a Mix is a Set.
is-deeply mix(<a b b>) (-) { a => 'x' }, (b => 2).Mix, 'a Mix without the keys of a hash';
is-deeply mix(<a b b>) (-) (a => 3, 'b'), (b => 1).Mix, 'a Mix without the items of a list';
is-deeply { a => 5 } (-) mix(<a b b>), (a => 4, b => -2).Mix, 'a hash without a Mix is weighed';

is ([[2, 3], 1] (|) <a>).keys.map(*.raku).sort.join(' '), '"a" $[2, 3] 1', 'a Set keeps the $ of an element';
is-deeply { a => bag(<x x>) } (+) mix(<a b b>), (a => 3, b => 2).Mix, 'a Bag weighs its total';
is-deeply (a => (x => 1.5).Mix).Mix, (a => 1.5).Mix, '... and a Mix';
is-deeply ([\x] [1..3, 4..6])[1], '1 2 3' x 3, 'a Range of an array as a count';

{
    my %set := set(1, 2);
    { %set := set(3, 4) }();
    is-deeply %set.keys.sort.List, (3, 4), 'a Set bound to a hash variable from a closure keeps its keys';
    is %set.^name, 'Set', '... and is that Set';
}
