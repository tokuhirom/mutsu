use Test;

# A range from NaN to anything else is empty, and a range without an end is
# the number Inf, offers nothing to pick and can be read from its end (#25240).

plan 6;

ok (True, False) before (1 .. Inf), 'before with an endless range';
is-deeply (1 .. Inf) cmp (1, 2), More, 'cmp of an endless range and a list';

subtest 'a range that starts at NaN has no elements' => {
    my $r = NaN .. 1;
    is-deeply $r.list, (), '.list';
    is-deeply $r.map(* + 1).List, (), '.map';
    is-deeply $r.grep(* > 0).List, (), '.grep';
    is-deeply $r.reverse.List, (), '.reverse';
    is-deeply $r.pairs.List, (), '.pairs';
    is-deeply $r[1], Nil, 'an index';
    my @a = $r.list;
    is @a.elems, 0, 'assigned to an array';
    nok $r %% 2, '%%';
    ok $r.is-lazy, '.is-lazy';
}

subtest 'a range without an end as a number' => {
    is -(1 .. *), -Inf, 'negated';
    is -(* .. 5), -Inf, 'one without a start';
    ok (-(NaN .. 1)).isNaN, 'one from NaN';
    is (1 .. Inf) ** 2, Inf, '**';
    is ((1 .. Inf) - 1i).re, Inf, 'with a Complex';
}

subtest 'nothing is chosen from a range without an end' => {
    is-deeply (1 .. *).pick, Nil, '.pick';
    is-deeply (1 .. *).pick(2).List, (), '.pick(2)';
    is-deeply (1 .. *).roll, Nil, '.roll';
    is-deeply (1 .. *).roll(2).List, (), '.roll(2)';
    throws-like { (1 .. *).rand.sink }, Exception, message => /'infinite range'/, '.rand';
    throws-like { (1 .. NaN).rand.sink }, Exception, message => /'NaN endpoint'/, '.rand with NaN';
}

subtest 'a range without a start read backwards' => {
    is-deeply (* .. 5).reverse.head(3).List, (5, 4, 3), 'to 5';
    is-deeply (* ..^ 5).reverse.head(3).List, (4, 3, 2), 'to 5, excluded';
    is-deeply (* .. 5.5).reverse.head(2).List, (5.5, 4.5), 'to a Rat';
}
