use Test;

# A hyper assignment stores the result of each pair before it reads the next
# one, so a target that is met twice is stepped twice (#25739). And `>>.=`
# assigns its answer: an element bound before is no longer one of the array.

plan 44;

{
    my @b = 1, 2;
    my $r = ((@b, @b) >>+=>> 1);
    is-deeply @b, [3, 4], 'an array named twice is stepped twice';
    is $r.gist, '([3 4] [3 4])', '... and the answer shows what it holds';
}
{
    my @b = 1, 2;
    (@b, @b) >>+=<< ((1, 1), (10, 10));
    is-deeply @b, [12, 13], 'with an operand for each';
}
{
    my %h = a => 1;
    my $r = ((%h, %h) >>+=>> 1);
    is %h<a>, 3, 'a hash named twice';
    is $r.gist, '({a => 3} {a => 3})', '... and the answer';
}
{
    my @b = 1, 2;
    (@b, @b[0]) >>+=>> 1;
    is-deeply @b, [3, 3], 'an array and one of its elements';
}
{
    my @b = 1, 2;
    ((@b, @b), @b) >>+=>> 1;
    is-deeply @b, [4, 5], 'at another depth';
}
{
    my $a = [1, 2];
    ($a, $a) >>+=>> 1;
    is-deeply $a, [3, 4], 'an array in a scalar';
}
{
    my int @b = 1, 2;
    (@b, @b) >>+=>> 1;
    is @b.join(' '), '3 4', 'a native array';
}
{
    my @b[2;2] = (1, 2), (3, 4);
    (@b, @b) >>+=>> 1;
    is @b.gist, "[[3 4]\n [5 6]]", 'a shaped array';
}
{
    my @b = 1, 2;
    (@b, @b) >>+=>> @b;
    is-deeply @b, [6, 8], 'the operand is the array, too';
}
{
    my @b = 1, 2;
    (@b, @b, @b) >>+=>> (1, 10);
    is-deeply @b, [13, 14], 'the operand is cycled';
}
{
    my @b = 1, 2;
    dies-ok { (@b, 5, @b) >>+=>> 1 }, 'a value is no target';
    is-deeply @b, [2, 3], '... and the pairs before it are stored';
}

# The left side is the shorter one and is cycled.
{
    my @a = 3, 2;
    my $r = (@a <<+=>> (1, 2, 3));
    is-deeply @a, [7, 4], 'a cycled target is stepped again';
    is $r.gist, '[7 4 7]', '... and the answer has it twice';
}
{
    my @a = 3, 2;
    @a <<~=>> <a b c d>;
    is-deeply @a, ['3ac', '2bd'], 'with ~=';
}
{
    my @a = 5, 2;
    @a <<min=>> (4, 6, 1);
    is-deeply @a, [1, 2], 'with min=';
}
{
    my $a = 3;
    my $r = ($a <<+=>> (1, 2, 3));
    is $a, 9, 'a scalar';
    is $r.gist, '(9 9 9)', '... and the answer';
}
{
    my @a = [1, 2], [3];
    @a <<+=>> (1, 2, 3);
    is-deeply @a, [[5, 6], [5]], 'the elements are arrays';
}
{
    my @a = 3;
    @a <<+=>> ((1, 2), (3, 4));
    is-deeply @a, [13], 'the operand is a list of lists';
}
{
    my int @a = 3, 2;
    @a <<+=>> (1, 2, 3);
    is @a.join(' '), '7 4', 'a native array is cycled';
}
{
    my @a = 1, 2;
    @a <<+=>> (@a, @a);
    is-deeply @a, [4, 12], 'the operand has the target in it';
}

# The operand is an element of the target.
{
    my @b = 1, 2;
    @b >>+=>> @b[0];
    is-deeply @b, [2, 4], 'a later pair reads the new element';
}
{
    my @b = 4, 2;
    @b >>/=>> @b[*-1];
    is-deeply @b, [2.0, 1.0], 'the last element is still the old one';
}
{
    my @b = 1, 2;
    my @c = 3, 4;
    @b >>+=>> @c[1];
    @c[1] = 9;
    is-deeply @b, [5, 6], 'an element of another array';
    @b >>+=>> @c[0];
    is-deeply @b, [8, 9], '... which is read each time';
}
{
    my @b = 1, 2;
    my @c = 3, 4;
    @b »=» @c[1];
    @c[1] = 9;
    is-deeply @b, [4, 4], 'an assigned element is not shared';
}
{
    my @b = 1, 2;
    my @c;
    { @b >>+=>> @c[1]; CONTROL { when CX::Warn { .resume } } }
    is-deeply @b, [1, 2], 'a missing element is read';
    is @c.elems, 0, '... and not made';
}

# `>>.=`
{
    my @a = 1, 2;
    my \e := @a[0];
    @a>>.=succ;
    is e, 2, '>>.= steps the bound element';
    e = 9;
    is-deeply @a, [2, 3], '... which is no longer in the array';
}
{
    my %h = a => 1;
    my \e := %h<a>;
    %h>>.=succ;
    e = 9;
    is-deeply %h, {a => 2}, 'an element of a hash';
}
{
    my @a = 1, 2;
    my $x = 5;
    @a[0] := $x;
    @a>>.=succ;
    $x = 0;
    is-deeply @a, [6, 3], 'a variable bound into the array';
}
{
    my @a = 1, 2;
    my $r := @a;
    my \w = @a.WHICH;
    @a>>.=succ;
    ok w eq @a.WHICH, 'the array is the same one';
    $r[0] = 9;
    is-deeply @a, [9, 3], '... under its other name as well';
}
{
    my @a = 1, 2;
    my \e := @a[0];
    @a[0, 1]>>.=succ;
    e = 9;
    is-deeply @a, [9, 3], 'a slice keeps the elements of its array';
}
{
    my @a = 1, 2;
    my \e := @a[0];
    @a>>++;
    e = 9;
    is-deeply @a, [9, 3], 'so does >>++';
}
{
    my @a = 1, 2;
    my \e := @a[0];
    @a >>+=>> 1;
    e = 9;
    is-deeply @a, [9, 3], 'and >>+=>>';
}

# A native element has no container of its own: what is bound to it is the
# position.
{
    my int @a = 1, 2, 3;
    my \e := @a[0];
    @a>>.=pred;
    e = 77;
    is @a.join(' '), '77 1 2', 'a name bound to a native element, after >>.=pred';
}
# A row of a shaped array is read, not turned into an element.
{
    my int @a[2;2] = (1, 2), (3, 4);
    my @i = 1, 2;
    @i >>+=<< @a[1];
    is @i.join(' '), '4 6', 'a row of a native array on the right';
    is @a.raku, 'array[int].new(:shape(2, 2), [1, 2], [3, 4])', '... stays a row';
    my @b[2;2] = (1, 2), (3, 4);
    @i >>+=<< @b[0];
    is @b.raku, 'Array.new(:shape(2, 2), [1, 2], [3, 4])', '... and one of a boxed array';
}
