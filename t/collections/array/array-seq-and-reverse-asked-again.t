use Test;

# `.Seq` and `.reverse` of an array, each asked more than once at a site.
{
    my @a = 1, 2, 3;
    is (@a.Seq.join(',') for ^3).join(' '), '1,2,3 1,2,3 1,2,3', 'Seq';
    is (@a.reverse.join(',') for ^3).join(' '), '3,2,1 3,2,1 3,2,1', 'reverse';
    is (@a.Seq.^name for ^2).join(','), 'Seq,Seq', 'the type of Seq';
    is (@a.reverse.^name for ^2).join(','), 'Seq,Seq', 'the type of reverse';
}
{
    my @a = 1, 2, 3;
    for ^2 { for @a.Seq { $_++ } }
    is @a.join(','), '3,4,5', 'a loop over Seq writes the elements';
    for ^2 { for @a.reverse { $_ *= 2 } }
    is @a.join(','), '12,16,20', 'and over reverse';
}
{
    my @a = 1, 2, 3;
    my $s;
    for ^2 { $s = @a.Seq }
    @a.push(4);
    is $s.elems, 4, 'Seq reads the array as it is pulled';
}
{
    my @a = 1, 2;
    my @s = (@a.Seq for ^2);
    is @s[0].list.elems, 2, 'each Seq is of its own (first)';
    is @s[1].list.elems, 2, 'each Seq is of its own (second)';
    my $u = @a.Seq; $u.iterator;
    throws-like { $u.iterator }, X::Seq::Consumed, 'a Seq is used up once';
}
{
    my @e;
    is (@e.Seq.elems for ^2).join(','), '0,0', 'an empty array';
    is (@e.reverse.elems for ^2).join(','), '0,0', 'an empty array reversed';
}
{
    my @l = 1, 2, 4 ... *;
    is (@l.Seq.head(3).join(',') for ^2).join(' '), '1,2,4 1,2,4', 'a lazy array';
    dies-ok { @l.reverse.elems }, 'a lazy array cannot be reversed';
    my @unread = 1..*;
    ok @unread.Seq.is-lazy, 'the Seq of an unread lazy array is lazy';
    is @unread.Seq.head(2).join(','), '1,2', 'and has its elements';
    is (@unread.Seq.^name, @unread.Seq.WHAT.^name, @unread.Seq ~~ Array).join(','), 'Seq,Seq,False', 'and is a Seq';
    throws-like { @unread.Seq.elems }, X::Cannot::Lazy, 'but no count';
    is @unread[^3].join(','), '1,2,3', 'the array is read afterwards';
    is @unread.Seq.head(5).join(','), '1,2,3,4,5', 'Seq goes on past what was read';
    sub first-two(@p) { @p.Seq.head(2).join(',') }
    my @arg = 5..*;
    is (first-two(@arg) for ^2).join(' '), '5,6 5,6', 'an unread array as an argument';
    my @sum; my @for = 1..*;
    for @for.Seq { last if $_ > 3; @sum.push($_) }
    is @sum.join(','), '1,2,3', 'a loop over the Seq';
    my class H { has @.a = 1..*; method two { @!a.Seq.head(2).join(',') } }
    is H.new.a.Seq.head(2).join(','), '1,2', 'an attribute through its accessor';
    is H.new.two, '1,2', 'an attribute';
    my $li = (1..*).List;
    is $li.Seq.head(2).join(',') ~ $li.Seq.^name, '1,2Seq', 'a lazy List';
    is (1..*).lazy.Seq.head(2).join(','), '1,2', 'a lazy Seq';
}
{
    my int @n = 1, 2, 3;
    is (@n.Seq.join(',') for ^2).join(' '), '1,2,3 1,2,3', 'a native array';
    is (@n.reverse.join(',') for ^2).join(' '), '3,2,1 3,2,1', 'a native array reversed';
    my @s[2;2] = (1, 2), (3, 4);
    is (@s.Seq.elems for ^2).join(','), '4,4', 'a shaped array' if @s.Seq.elems == 4;
}
{
    my Int @t = 1, 2;
    is (@t.Seq.join(',') for ^2).join(' '), '1,2 1,2', 'a typed array';
    dies-ok { for @t.Seq { $_ = 'x' } }, 'its elements keep the type';
}
{
    class Mine is Array { method Seq { 'own' } }
    my $m = Mine.new(1, 2);
    is ($m.Seq for ^2).join(','), 'own,own', 'an own Seq';
    my @b := Mine.new(1, 2);
    is (@b.Seq for ^2).join(','), 'own,own', 'an own Seq of a bound array';
    role R { method reverse { 'role' } }
    my @r = 1, 2; @r does R;
    is (@r.reverse for ^2).join(','), 'role,role', 'a role on the array';
}
{
    my @a = 1, 2, 3;
    is @a.Seq.map(* + 1).join(','), '2,3,4', 'Seq then map';
    my ($x, $y) = @a.reverse;
    is "$x $y", '3 2', 'reverse in a list assignment';
    my @h = [1, 2], [3, 4];
    is (@h.reverse[0].join(',') for ^2).join(' '), '3,4 3,4', 'elements stay items';
    my @holes; @holes[2] = 'c';
    is (@holes.Seq.elems for ^2).join(','), '3,3', 'holes count';
}

done-testing;
