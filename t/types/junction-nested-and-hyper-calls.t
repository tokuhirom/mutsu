use Test;

# A method, a hyper operator and the definedness operators on a Junction whose
# eigenstates are lists, undefined, or Junctions themselves.

plan 27;

{
    my $j = 1 | (2 & 3);
    is $j.keys.raku, 'any((0,).Seq, all((0,).Seq, (0,).Seq))', '.keys threads through both levels';
    is $j.list.raku, 'any((1,), all((2,), (3,)))', '.list';
    is $j.elems.raku, 'any(1, all(1, 1))', '.elems';
    is $j.pairs.raku, 'any((0 => 1,).Seq, all((0 => 2,).Seq, (0 => 3,).Seq))', '.pairs';
    is $j.Array.raku, 'any([1], all([2], [3]))', '.Array';
    is (1 | 2).none.elems.raku, 'any(none(1), none(1))', 'a junction of none junctions keeps them';
}

{
    is (any(1, 2)>>.succ).raku, 'any((2,), (3,))', '>>.method on a junction of values';
    is (all(1, (2, 3))>>.succ).raku, 'all((2,), (3, 4))', '... with a list among them';
    is ((1 | (2 & 3))>>.succ).raku, 'any((2,), all((3,), (4,)))', '... with a junction among them';
    is (any(1, 2)>>.Str>>.chars).raku, 'any((1,), (1,))', '... chained';
    is (any(1, 2)>>.&{ $_ + 1 }).raku, 'any((2,), (3,))', '>>.&{ } on a junction';
    is (-«any(1, 2)).raku, 'any((-1,), (-2,))', 'a hyper prefix';
    is ((1 | 2, 3)>>.succ).raku, '(any(2, 3), 4)', 'a junction inside a list stays an element';
}

{
    is ((1, 2) »+» any(1, 2)).raku, 'any((2, 3), (3, 4))', 'a list »+» a junction';
    is (any(1, 2) «+» (1, 2)).raku, 'any((2, 3), (3, 4))', 'a junction «+» a list';
    is ((1 | 2, 3) »+» (1, 2)).raku, '(any(2, 3), 5)', 'a junction inside a list';
}

{
    my $all = all(1, Int);
    my $one = one(1, 2, 1);
    is ($all // 5), 5, '// takes its right side when an eigenstate of all() is undefined';
    is ($one // 5), 5, '... and when one() has more than one defined';
    is (any(Int, 1) // 5).raku, 'any(Int, 1)', 'any() is defined through one eigenstate';
    is (none(Int, Str) // 5).raku, 'none(Int, Str)', 'none() through none';
    is ($one orelse 6), 6, 'orelse';
    is ($one andthen 7).elems, 0, 'andthen';
    is defined($all), False, 'defined()';
    my $said = '';
    with $all { $said ~= 'with' } else { $said ~= 'else' }
    without $all { $said ~= ' without' }
    is $said, 'else without', 'with and without';
    my $x = all(1, Int);
    $x //= 8;
    is $x, 8, '//=';
}

{
    my @seen;
    for any(1, 2)>>.succ { @seen.push(.raku) }
    is @seen.elems, 1, 'a hyper call on a junction is one junction';
    ok (any(1, 2)>>.succ).gist.starts-with('any('), '... that says so';
}
