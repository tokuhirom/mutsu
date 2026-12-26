use Test;

# Collections as operands of `+`, `cmp`, `max` and `min`, and STORE on a shaped
# array (#24627).

plan 3;

subtest 'two Ranges are two counts' => {
    plan 6;
    is-deeply (1..3) + (1..2), 5, '+';
    is-deeply (1..2) + (1..*), Inf, '... Inf for one without an end';
    ok (1..10**12) == 10**12, '... also of a long one';
    is-deeply (1..3) * (1..2), 6, '*';
    is-deeply Date.new('2026-01-01') + (1..3), 61044, 'a Range beside a Date';
    is-deeply (1..3) + 2, 3..5, 'beside a number a Range is moved';
}

subtest 'a Hash is the list of its pairs beside a list' => {
    plan 5;
    my %h = a => 1;
    is-deeply %h cmp <a z>, More, 'a pair is ordered after its key';
    is-deeply <a z> cmp %h, Less, '... also on the right';
    is-deeply (%h max <a z>), %h, 'max';
    my %max = a => 1, b => 2;
    %max max= <a z>;
    is-deeply %max, {a => 1, b => 2}, 'max= keeps the hash';
    my %min = a => 1, b => 2;
    %min min= <a z>;
    is-deeply %min, {a => 'z'}, 'min= stores the list';
}

subtest 'STORE keeps the shape of an array' => {
    plan 6;
    my @a[3] = 1, 2, 3;
    @a.STORE((4, 5));
    is-deeply @a.shape, (3,), 'one dimension';
    is @a.raku, 'Array.new(:shape(3,), [4, 5, Any])', '... with the rest unset';
    dies-ok { @a.STORE((4, 5, 6, 7)) }, 'more values than places are refused';
    my int @n[3] = 1, 2, 3;
    @n.STORE((4, 5));
    is-deeply @n.list, (4, 5, 0), 'a native array is filled with zero';
    my @m[2;2] = (1, 2), (3, 4);
    my $same := @m;
    @m.STORE(((5, 6),));
    is-deeply @m.shape, (2, 2), 'two dimensions';
    is $same[0;1], 6, 'the array itself is changed';
}
