use Test;

# A list that lands in an element, or in a variable, is one item there.

plan 47;

{
    my Array @a;
    @a[0, 1] = [1, 2], [3];
    is @a.raku, 'Array[Array].new($[1, 2], $[3])', 'a slice of a typed array';
    my @copy = @a[0];
    is @copy.elems, 1, '... whose elements are items';
    is flat(@a[0], 1).elems, 2, '... for flat too';
    @a[0, 1] = @a[1, 0];
    is @a.raku, 'Array[Array].new($[3], $[1, 2])', '... and after a swap';
    @a[0 .. 1] = [5, 6], [7];
    is @a[0].raku, '$[5, 6]', '... with a range';
    my Hash @h;
    @h[0, 1] = {a => 1}, {b => 2};
    is @h[1].raku, '${:b(2)}', '... of hashes';
    my $r := @a[0, 1] = [1], [2];
    is @a[1].raku, '$[2]', '... used as a value';
}
{
    my @a is default([1, 2]);
    is @a[2].raku, '$[1, 2]', 'an array\'s default is read as an item';
    my @copy = @a[2];
    is @copy.elems, 1, '... in a list assignment';
    is @a.default.raku, '[1, 2]', '... but .default is the list';
    @a[1] = Nil;
    is @a[1].raku, '$[1, 2]', '... and Nil stores it as an item';
    my %h is default((1, 2));
    is %h<x>.raku, '$(1, 2)', 'a hash\'s default';
    is %h.default.raku, '(1, 2)', '... and its .default';
    my $s is default([1, 2]);
    my @from = $s;
    is @from.elems, 1, 'a scalar\'s default';
    is $s.VAR.default.raku, '[1, 2]', '... and its .VAR.default';
    my @i is default(5);
    is @i[3], 5, 'a default that is no list';
}
{
    my Array @a[2] = [1, 2], [3];
    is @a.raku, 'Array[Array].new(:shape(2,), [[1, 2], [3]])', 'arrays in a typed array of a fixed size';
    is @a.map(*.elems).List, (2, 1), '... are what .map sees';
    @a[1].push(4);
    is @a[1], '3 4', '... and can grow';
    @a = [4], [5, 6];
    is @a[1].elems, 2, '... and are replaced by an assignment';
    my List @l[2] = (1, 2), (3,);
    is @l.raku, 'Array[List].new(:shape(2,), [(1, 2), (3,)])', '... Lists as well';
    my Array @short[2] = [1, 2],;
    is @short.raku, 'Array[Array].new(:shape(2,), [[1, 2], Array])', '... with a slot to spare';
    dies-ok { my Array @w[2] = [1, 2], 5 }, '... but no Int';
    dies-ok { my Int @w[2] = [1, 2], [3] }, 'no array is an Int';
    my class C { has Array @.a[2] }
    is C.new(a => ([1, 2], [3])).a.map(*.elems).List, (2, 1), '... in an attribute';
}
{
    my @a[2] = [1, 2], [3];
    is @a.map(*.elems).List, (2, 1), '.map over an untyped one';
    is @a.grep(*.elems > 1).elems, 1, '... .grep';
    is @a.flat.elems, 2, '... .flat';
    is @a.join('|'), '1 2|3', '... .join';
    is @a.sort(*.elems).map(*.elems).List, (1, 2), '... .sort';
    my @b[2, 2];
    @b[0;1] = [1, 2];
    is @b.map(*.raku).List, ('Any', '$[1, 2]', 'Any', 'Any'), '... and with two dimensions';
}
{
    my Hash @a[2, 1];
    is @a[0;0].raku, 'Hash', 'an array of hashes with two dimensions';
    @a[0;0] = {a => 1};
    is @a[0;0]<a>, 1, '... takes a hash';
    @a = ({a => 1},), ({b => 2},);
    is @a.raku, 'Array[Hash].new(:shape(2, 1), [{:a(1)},], [{:b(2)},])', '... and rows of them';
    dies-ok { @a = ({a => 1},), (5,) }, '... but no Int';
    my Int @one[1, 2] = ((1, 2),);
    is @one.raku, 'Array[Int].new(:shape(1, 2), [1, 2],)', 'a single row';
    my @plain[1, 2] = ((1, 2),);
    is @plain.raku, 'Array.new(:shape(1, 2), [1, 2],)', '... of an untyped array';
}
{
    my Int @a[2] = 1, 2;
    is @a.Array.raku, 'Array[Int].new(1, 2)', '.Array keeps the element type';
    is @a.List.raku, '(1, 2)', '... and .List has none';
}
{
    my @n = 1, 2;
    my Int(Str) @b;
    dies-ok { @b = @n, '3' }, 'Int(Str) converts no array';
    dies-ok { @b = (1, 2), '3' }, '... and no list';
    @b = '5', '6';
    is-deeply @b[1], 6, '... but a string';
    @b = '5', 7;
    is-deeply @b[1], 7, '... and keeps an Int';
    @b = Nil, '1';
    is-deeply @b[1], 1, '... beside a Nil';
    my Int() @any = '5', 1.5, [1, 2, 3];
    is @any, '5 1 3', 'Int() converts anything';
    my Str(Int) @s = 1, 'x';
    is-deeply @s.List, ('1', 'x'), 'Str(Int)';
    my Array(List) @l = (1, 2), (3,);
    is @l[0].elems, 2, 'Array(List)';
}
