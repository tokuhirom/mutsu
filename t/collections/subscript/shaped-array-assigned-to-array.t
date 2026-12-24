use Test;

# A shaped array assigned to an array: it must have the target's shape, and its
# elements are copied, never shared (#23510).

plan 40;

{
    my @a[2;2];
    my @b[2;3];
    throws-like { @a = @b }, X::Assignment::ArrayShapeMismatch,
        message => 'Cannot assign an array of shape 2 3 to an array of shape 2 2',
        'another shape is refused';
    my @c[3];
    my @d[2];
    throws-like { @c = @d }, X::Assignment::ArrayShapeMismatch,
        message => 'Cannot assign an array of shape 2 to an array of shape 3',
        'a shorter source is refused';
    sub by-name { @c = @d; 1 }
    throws-like { by-name }, X::Assignment::ArrayShapeMismatch, 'the same from a sub';
    throws-like { my @e[4]; @a = @e }, X::Assignment::ArrayShapeMismatch,
        'another number of dimensions is refused';
    throws-like 'my @b[2;3]; my @a[2;2] = @b', X::Assignment::ArrayShapeMismatch,
        'the same in a declaration';
}

{
    my @b[2;2] = (1, 2), (3, 4);
    my @a[2;2];
    @a = @b;
    @a[0;0] = 9;
    is @b[0;0], 1, 'the rows of the source are not shared';
    is @a[0;0], 9, 'the target takes the store';
    my @c[2;2];
    sub by-name { @c = @b }
    by-name;
    @c[0;0] = 9;
    is @b[0;0], 1, 'nor by an assignment in a sub';
    my @d[2;2];
    my \alias = @d;
    alias = @b;
    alias[1;1] = 9;
    is @b[1;1], 4, 'nor through a sigilless alias';
    is @d[1;1], 9, 'which is the array itself';
}

{
    my @b[2;2] = (1, 2), (3, 4);
    my @a = @b;
    is-deeply @a, [1, 2, 3, 4], 'a plain array takes the elements';
    @a.push(5);
    is @a.elems, 5, 'and grows';
    my @c = 1, 2, 3;
    @c = @b;
    is-deeply @c, [1, 2, 3, 4], 'the same when assigned later';
    my @one[2] = 7, 8;
    @c = @one;
    is-deeply @c, [7, 8], 'a one-dimensional source';
}

{
    my Int @a[2];
    my @s[2] = 'x', 'y';
    throws-like { @a = @s }, X::TypeCheck::Assignment, 'elements are type checked';
    my @holes[2];
    throws-like { @a = @holes }, X::TypeCheck::Assignment, 'an unset element is an Any';
    my @n[2] = 1, 2;
    @a = @n;
    is @a.of.^name, 'Int', 'the target keeps its element type';
    my int8 @i[2;2];
    my @w[2;2] = (300, 2), (3, 4);
    @i = @w;
    is @i[0;0], 44, 'a native target stores in its width';
    is @i.^name, 'array[int8]', 'and stays native';
}

{
    class Grid {
        has @.x[2;2] is rw;
        has @.plain;
        method set(@v) { @!x = @v }
    }
    my @b[2;2] = (1, 2), (3, 4);
    my $g = Grid.new(x => @b);
    $g.x[0;0] = 9;
    is @b[0;0], 1, 'a constructor argument is copied';
    $g.set(@b);
    $g.x[0;0] = 8;
    is @b[0;0], 1, 'so is an assignment in a method';
    is $g.x[0;0], 8, 'the attribute takes the store';
    $g.x = @b;
    $g.x[0;0] = 7;
    is @b[0;0], 1, 'and one through the accessor';
    my @other[2;3];
    throws-like { Grid.new(x => @other) }, X::Assignment::ArrayShapeMismatch,
        'a constructor argument of another shape';
    throws-like { $g.set(@other) }, X::Assignment::ArrayShapeMismatch,
        'an assignment of another shape';
    throws-like { $g.x = @other }, X::Assignment::ArrayShapeMismatch,
        'an accessor assignment of another shape';
    $g.set(((5, 6), (7, 8)));
    is $g.x.shape, (2, 2), 'a list keeps the shape of the attribute';
    is $g.x[1;0], 7, 'and fills it';
    is Grid.new(x => ((1, 2), (3, 4))).x[1;1], 4, 'a list given to the constructor';
    is-deeply Grid.new(plain => @b).plain, [1, 2, 3, 4], 'a plain attribute takes the elements';

    class Row {
        has Int @.x[3];
        has @.y[2];
        submethod BUILD(:@!x, :$y) { @!y = $y }
    }
    my $r = Row.new(x => (1, 2), y => 5);
    is $r.x.raku, 'Array[Int].new(:shape(3,), [1, 2, Int])', 'an attributive parameter';
    is $r.y.shape, (2,), 'an assignment in BUILD keeps the shape';
}

{
    my @a[2] = [1, 2], [3, 4];
    is @a.raku, 'Array.new(:shape(2,), [[1, 2], [3, 4]])', 'lists are elements';
    my @b[2] = 1..2, 3..4;
    is @b.raku, 'Array.new(:shape(2,), [1..2, 3..4])', 'so are ranges';
    is Array.new(:shape(2), [1, 2]).raku, 'Array.new(:shape(2,), [1, 2])',
        'the lone argument of .new is the list';
    my @c[2];
    @c = @a;
    @c[1] = 5;
    is @a[1], [3, 4], 'elements that are lists are copied as elements';
}

{
    my @a[2;2];
    throws-like { @a.BIND-POS(5, 0, 1) }, Exception,
        message => 'Index 5 for dimension 1 out of range (must be 0..1)', 'BIND-POS';
    throws-like { @a.BIND-POS(0, 5, 1) }, Exception,
        message => 'Index 5 for dimension 2 out of range (must be 0..1)', 'its second index';
    my @b[2];
    throws-like { @b.BIND-POS(5, 1) }, Exception,
        message => 'Index 5 for dimension 1 out of range (must be 0..1)', 'with one index';
    throws-like { @b.ASSIGN-POS(5, 1) }, Exception,
        message => 'Index 5 for dimension 1 out of range (must be 0..1)', 'ASSIGN-POS';
}
