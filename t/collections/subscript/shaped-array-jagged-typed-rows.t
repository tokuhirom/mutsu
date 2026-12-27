use v6;
use Test;

# The rows of a typed array with an open dimension are arrays of its type
# (#25111). Every row was run on Rakudo 2026.11.

plan 41;

my int @a[2;*];
@a[0;1] = 4;
is @a[0;0], 0, 'a skipped slot is 0';
is @a[1;0], 0, 'and so is a slot of an empty row';
is @a[0].^name, 'array[int]', 'a row is a native array';
is @a.^name, 'array[int]', 'as the whole is';
is @a.raku, 'array[int].new(:shape(2, *), (array[int].new(0, 4), array[int].new()))', '.raku';
is @a.of, int, '.of';
is @a[0].of, int, '.of a row';
is @a.elems, 2, '.elems';
is @a[1].elems, 0, 'reading made no slot';

@a[0;1]++;
is @a[0].gist, '[0 5]', '++';
@a[0;0] += 5;
is @a[0].gist, '[5 5]', '+=';
@a[0;0,1] = 5, 6;
is @a[0].gist, '[5 6]', 'a slice';
@a[0][2] = 5;
is @a[0].gist, '[5 6 5]', 'through the row';
@a[0] = 1, 2;
is @a[0].gist, '[1 2]', 'a whole row';
is @a[0].^name, 'array[int]', 'stays native';
@a[0].push(7);
is @a[0].gist, '[1 2 7]', 'push to a row';
is @a[0].map(* + 1).gist, '(2 3 8)', '.map of a row';

throws-like { @a[0;0] = 'a' }, X::TypeCheck, 'a value of another type',
    message => 'Type check failed in assignment to int array element #0; expected int but got Str ("a")';
throws-like { @a[0;1] = Nil }, X::TypeCheck, 'Nil',
    message => 'Type check failed in assignment to int array element #1; expected int but got Nil (Nil)';
throws-like { @a[2;0] = 3 }, X::AdHoc, 'a row too many',
    message => 'Index 2 for dimension 1 out of range (must be 0..1)';

{
    my int @b[2;*] = (1, 2), (3, 4, 5);
    is @b.raku, 'array[int].new(:shape(2, *), (array[int].new(1, 2), array[int].new(3, 4, 5)))', 'an initializer';
    @b = (6, 7), (8,);
    is @b.raku, 'array[int].new(:shape(2, *), (array[int].new(6, 7), array[int].new(8)))', 'a list assignment';
}
{
    my int8 @b[2;*];
    @b[0;1] = 300;
    is @b[0;1], 44, 'a narrow type wraps';
    my num @c[2;*];
    @c[0;1] = 4e0;
    is-deeply @c[0;0], 0e0, 'num';
    my str @d[2;*];
    @d[0;1] = 'x';
    is @d[0;1], 'x', 'str';
    is @d[0].elems, 2, 'and its row';
}
{
    my int @b[*;2];
    @b[1;1] = 3;
    is @b.raku, 'array[int].new(:shape(*, 2), (array[int].new(:shape(2,), [0, 0]), array[int].new(:shape(2,), [0, 3])))',
        'an open first dimension';
    my int @c[*;*];
    @c[2;1] = 3;
    is @c.raku, 'array[int].new(:shape(*, *), (array[int].new(), array[int].new(), array[int].new(0, 3)))', 'both open';
    is @c[0;5], 0, 'a slot past the end';
    my int @d[2;2;*];
    @d[1;0;2] = 5;
    is @d[1;0].gist, '[0 0 5]', 'three dimensions';
}

# An object type.
{
    my Int @b[2;*];
    is-deeply @b[1;0], Int, 'a missing slot of a typed row';
    is @b.raku, 'Array[Int].new(:shape(2, *), (Array[Int].new(), Array[Int].new()))', '.raku';
    @b[0] = 1, 2;
    is @b[0].gist, '[1 2]', 'a whole row';
    is @b[0].^name, 'Array[Int]', 'of the type';
    @b[0] = 5;
    is @b[0].gist, '[5]', 'one item';
    throws-like { @b[0] = 1, 'a' }, X::TypeCheck::Assignment, 'an item of another type';
    my Int @c[*;2];
    @c[1;1] = 3;
    is @c.raku, 'Array[Int].new(:shape(*, 2), (Array[Int].new(:shape(2,), [Int, Int]), Array[Int].new(:shape(2,), [Int, 3])))',
        'an open first dimension';
    my Int @d[1;*];
    @d[0;1] = 3;
    is @d.raku, 'Array[Int].new(:shape(1, *), (Array[Int].new(Int, 3),))', 'one row';
}
{
    is array[int].new(:shape(2, *)).raku,
        'array[int].new(:shape(2, *), (array[int].new(), array[int].new()))', 'array[int].new(:shape)';
    class C { has int @.a[2;*]; method s { @!a[0;1] = 4; @!a.raku } }
    is C.new.s, 'array[int].new(:shape(2, *), (array[int].new(0, 4), array[int].new()))', 'an attribute';
    class D { has Int @.a[2;*]; method s { @!a[0;1] = 4; @!a[0;0] } }
    is-deeply D.new.s, Int, 'a typed attribute';
}

# vim: expandtab shiftwidth=4
