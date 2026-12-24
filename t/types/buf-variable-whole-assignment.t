use Test;

# `@buf = LIST` on a variable that holds a Buf is Buf.STORE: the elements are
# replaced in the Buf itself (#23748).

plan 21;

{
    my @c is buf8 = 1, 2;
    my $same = @c;
    @c = 3, 4, 5;
    is-deeply @c.List, (3, 4, 5), 'an assignment';
    is-deeply $same.List, (3, 4, 5), 'is seen through another name';
    @c = ();
    is $same.elems, 0, 'an empty list';
    @c = 1..3;
    is-deeply $same.List, (1, 2, 3), 'a Range';
    @c = blob8.new(7, 8);
    is-deeply $same.List, (7, 8), 'a Blob';
    @c = @c.reverse;
    is-deeply $same.List, (8, 7), 'its own elements';
    @c = 9;
    is-deeply $same.List, (9,), 'one value';
    is-deeply (@c = 5, 6).List, (5, 6), 'the value of the assignment';
    isa-ok @c, Buf, 'the variable still holds a Buf';
}
{
    my @c is buf8 = 1, 2;
    my &store = { @c = 3, 4 };
    store;
    is-deeply @c.List, (3, 4), 'in a closure';
    isa-ok @c, Buf, 'which leaves a Buf';
    sub inner { @c = 5, 6 }
    inner;
    is-deeply @c.List, (5, 6), 'in a sub';
}
sub parameter(@x) { @x = 9, 9 }
{
    my @c is buf8 = 1, 2;
    parameter(@c);
    is-deeply @c.List, (9, 9), 'through a parameter';
}
{
    my @c := buf8.new(1, 2);
    @c = 3, 4;
    is-deeply @c.List, (3, 4), 'a bound Buf';
}
{
    my @c is Buf[int16] = 300, 2;
    @c = 400, -1;
    is-deeply @c.List, (400, -1), 'Buf[int16]';
}
for 1, 2 -> $n {
    my @c is buf8 = $n, 2;
    is-deeply @c.List, ($n, 2), "a declaration in a loop, $n";
}
my $buf = buf8.new(1, 2);
ok $buf.STORE((3, 4, 5)) === $buf, '.STORE answers the Buf';
is-deeply $buf.List, (3, 4, 5), 'and replaces its elements';
$buf.STORE(5);
is-deeply $buf.List, (5,), 'by one value too';
dies-ok { blob8.new(1).STORE((2,)) }, 'a Blob has no store';
