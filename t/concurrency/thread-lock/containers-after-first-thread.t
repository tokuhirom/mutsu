use Test;

# What a program does with its containers does not change once it has started
# a thread.

plan 24;

await start { 1 };

{
    sub f { state Int $x = 1; $x = 'a' }
    dies-ok { f() }, 'a state variable keeps its type';
}
{
    my @r;
    for ^3 { ENTER { state $n = 0; @r.push: $n++ } }
    is-deeply @r, [0, 1, 2], 'a state variable in ENTER is kept';
}
{
    my %h = a => 1;
    my $h = %h;
    %$h<b> = 2;
    is %h.elems, 2, 'a write through %$h reaches the hash';
}
{
    my @a = 1, 2, 3;
    @a.deepmap({ $_++ });
    is-deeply @a, [2, 3, 4], 'deepmap hands out the elements';
    @a.nodemap({ $_++ });
    is-deeply @a, [3, 4, 5], '... and so does nodemap';
}
{
    my @a = 1, 2;
    my @b = 3, 4;
    $_[0]++ for @a Z @b;
    is-deeply @a, [2, 3], 'the rows of Z hold the elements';
    $_[1]++ for @a X @b;
    is-deeply @b, [5, 6], '... and so do those of X';
}
{
    my %h = a => 1, b => 2;
    my @a = %h;
    .value = 5 for @a;
    is-deeply %h, {a => 5, b => 5}, 'the pairs of a hash assigned to an array';
}
{
    my @l = 1, 2, 3 ... *;
    @l[0];
    my @c = @l[^3];
    @c.push: 9;
    is-deeply @c, [1, 2, 3, 9], 'a copy of a part of a lazy array';
    my @m = @l;
    nok @m =:= @l, 'a copy of a lazy array is another array';
}
{
    my @s[3] = 1, 2, 3;
    $_++ for @s.skip(1);
    is-deeply @s.List, (1, 3, 4), 'skip of a shaped array hands out its elements';
}
{
    my $h = my Int %t = a => 1;
    is $h.raku, '$(my Int % = :a(1))', 'an itemized typed hash shows its $';
    my @g;
    @g[0] = %t;
    is @g.raku, '[(my Int % = :a(1)),]', '... but not as an element of an array';
    my $r := @g[0];
    is @g.raku, '[(my Int % = :a(1)),]', '... also when a name is bound to it';
}
{
    my Int @i;
    like @i.pop.exception.message, /'Array[Int]'/, 'the empty array is named by its type';
    like @i.shift.exception.message, /'Array[Int]'/, '... by shift too';
}
{
    my $v = BEGIN { 5 };
    my $w;
    BEGIN $w = 7;
    is $v, 5, 'the value of a BEGIN block';
    is $w, 7, 'a variable that BEGIN assigned';
}
{
    my @a = 3, 1, 2;
    .value++ for @a.pairs;
    is-deeply @a, [4, 2, 3], 'pairs hands out the elements';
    is-deeply @a.minpairs, (1 => 2,).Seq, 'minpairs';
}
{
    my @a = 1, 2;
    my $c = \(@a[0]);
    $c[0]++;
    is-deeply @a, [2, 2], 'a Capture holds the element';
}
{
    my $s = 'a';
    my $t = 'a';
    ok $s eq $t, 'eq of strings';
    my @a = 1, 2;
    ok @a eq '1 2', 'eq of an array';
    is ~@a, '1 2', 'an array as a string';
}
