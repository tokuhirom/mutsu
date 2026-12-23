use Test;

# An Array made from a Seq holds the values of its elements in containers of
# its own (#23330). It used to take the source's containers over, so writing to
# the new Array changed the source.

plan 22;

my @a;
sub untouched($name, &make) {
    @a = 1, 2;
    my \made = make();
    made[0] = 9;
    is-deeply @a, [1, 2], "$name leaves its source alone";
    is made[0], 9, "$name can be written";
}

untouched '.flat.Array',       { @a.flat.Array };
untouched '(Z).flat.Array',    { (@a Z @a).flat.Array };
untouched '.Seq.Array',        { @a.Seq.Array };
untouched '.grep.Array',       { @a.grep({ True }).Array };
untouched '.head.Array',       { @a.head(2).Array };
untouched '.values.Array',     { @a.values.Array };
untouched 'gather take-rw',    { (gather { take-rw @a[0]; take 5 }).Array };
untouched 'Array.new(Seq)',    { Array.new(@a.flat) };
untouched 'Array[Int].new',    { Array[Int].new(@a.flat) };

{
    my %h = a => 1;
    my \v = %h.values.Array;
    v[0] = 9;
    is %h<a>, 1, '%h.values.Array leaves the hash alone';
}
{
    @a = 1, 2;
    my \l = @a.flat.List;
    l[0] = 9;
    is-deeply @a, [9, 2], '.List keeps the containers';
}
{
    my @n = [1, 2], [3, 4];
    is @n.grep({ True }).Array.raku, '[[1, 2], [3, 4]]', 'array elements stay itemized';
    my $x = 1;
    my \made = Array.new($x, 2);
    made[0] = 9;
    is $x, 1, 'Array.new copies a scalar argument';
}
