use Test;

# A slice is the List of the elements' containers: what holds one sees a later
# store into the array, however the subscript is written (#24692).

plan 34;

{
    my @a = 1, 2, 3, 4;
    my $r = @a[*-4 .. *-3];
    @a[0] = 'x';
    is $r, ('x', 2), 'a range that counts from the end';
}
{
    my @a = 1, 2, 3, 4;
    my $r = @a[0, 1 ... 2];
    @a[0] = 'x';
    is $r, ('x', 2, 3), 'a sequence';
}
{
    my @a = 1, 2, 3, 4;
    my $r = @a[(0, 1).Seq];
    @a[0] = 'x';
    is $r, ('x', 2), 'a Seq';
}
{
    my @a = 1, 2, 3, 4;
    my $r = @a[@a.keys.grep(* < 2)];
    @a[0] = 'x';
    is $r, ('x', 2), 'the list a method answers';
}
{
    my @a = 1, 2, 3, 4;
    my $i = (0, 1);
    my $r = @a[|$i];
    @a[0] = 'x';
    is $r, ('x', 2), 'a slipped list';
}
{
    my @a = 1, 2, 3, 4;
    my $r = @a[(0, 1), 2];
    @a[0] = 'x';
    is $r.raku, '$(("x", 2), 3)', 'a list among the indices';
}
{
    my @a = 1, 2, 3, 4;
    my $r = @a[1 .. *, 0];
    @a[1] = 'x';
    is $r.raku, '$(("x", 3, 4), 1)', 'an endless range among the indices';
}
{
    my @a = 1, 2, 3, 4;
    my @r = @a[(0, 1), 2];
    @a[0] = 'x';
    is @r.raku, '[("x", 2), 3]', 'its lists are items of an Array';
}
{
    my @a = 1, 2, 3;
    my $r = @a[(0, 1), (7,)];
    is $r.raku, '$((1, 2), (Any,))', 'a missing element';
    is @a.elems, 3, 'which is not created';
}
{
    my @a = [1, 2], [3, 4];
    my $r = @a[*;0];
    @a[0][0] = 'x';
    is $r, ('x', 3), 'a slice of more dimensions';
}

# Loops that write the items.
{
    my @a = 1 .. 5;
    for @a[(0, 1), 2] { .[0]++ if $_ ~~ List }
    is @a, (2, 2, 3, 4, 5), 'the topic is the inner list';
}
{
    my @a = 1 .. 5;
    for @a[(0, 1), (2,)] -> $x { $x[0]++ }
    is @a, (2, 2, 4, 4, 5), 'and so is a parameter';
}
{
    my @a = 1 .. 5;
    $_++ for flat @a[(0, 1), (2,)];
    is @a, (2, 3, 4, 4, 5), 'flat';
}
{
    my @a = 1 .. 5;
    $_++ for @a[(0, 1), (2,)].flat;
    is @a, (2, 3, 4, 4, 5), '.flat';
}
{
    my @a = 1, 1, 1;
    $_ = 9 for @a.roll(50);
    is-deeply @a.unique.sort.tail, 9, '.roll gives the containers';
}

# Binding and passing.
{
    my @a = 1 .. 5;
    my @c := @a[(0, 1), 2];
    @c[0][0] = 'x';
    is @a[0], 'x', ':=';
}
{
    my @a = 1 .. 5;
    sub f(\x) { x[0][0] = 'x' }
    f(@a[(0, 1), 2]);
    is @a[0], 'x', 'a sigilless parameter';
}
{
    my @a = 1 .. 5;
    sub f(@x) { @x[0][1] = 'x' }
    f(@a[(0, 1), 2]);
    is @a[1], 'x', 'an @ parameter';
}

# Stored as one item of a container.
{
    my @a = 1, 2, 3;
    my (@c, %h, @n);
    @c.push(@a[0, 1]);
    @c.unshift(@a[0, 2]);
    push @c, @a[0, 1];
    @c.push(@a[0, 1], 5);
    %h<k> = @a[0, 1];
    %h<o> //= @a[0, 1];
    @n[0][1] = @a[0, 1];
    my $list  = [@a[0, 1], 4];
    my $alone = [@a[0, 1],];
    my $hash  = { k => @a[0, 1] };
    my @item  = $(@a[0, 1]),;
    my $flat  = [@a[0, 1]];
    @a[0] = 'x';
    is @c[1], ('x', 2), '.push';
    is @c[0], ('x', 3), '.unshift';
    is @c[2], ('x', 2), 'push';
    is @c[3], ('x', 2), '.push of several';
    is @c.elems, 5, 'each is one item';
    is %h<k>, ('x', 2), 'a hash element';
    is %h<o>, ('x', 2), '//=';
    is @n[0][1], ('x', 2), 'a nested element';
    is $list[0], ('x', 2), 'an item of [ ]';
    is $alone[0], ('x', 2), 'the only one, with a comma';
    is $hash<k>, ('x', 2), 'a value of { }';
    is @item[0], ('x', 2), '$( )';
    is $flat, (1, 2), 'taken apart, it gives its values';
}
{
    my %a = a => 1, b => 2;
    my @c;
    @c.push(%a<a b>);
    %a<a> = 'x';
    is @c[0], ('x', 2), 'a slice of a hash';
}
{
    my @a = 1, 2, 3;
    my @c = 0, 0;
    @c[0, 1] = @a[0, 1];
    @a[0] = 'x';
    is @c, (1, 2), 'a slice store copies the values';
}
