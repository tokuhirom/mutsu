use Test;

# Since Rakudo 2026.12 `Array.splice` assigns each inserted value to a container
# with the array's own descriptor, so it fails and coerces as an element
# assignment does (#23480). A native array unboxes the values.

plan 28;

sub message(&code) { my $ = try code; $! ?? "$!.^name(): $!.message()" !! 'lived' }

my Int @a = 1, 2, 3;
is message({ @a.splice(0, 1, 4, 'x') }),
    'X::TypeCheck::Assignment: Type check failed for an element of @a; expected Int but got Str ("x")',
    'the first wrong value is named';
is message({ splice @a, 1, 1, 2.5 }),
    'X::TypeCheck::Assignment: Type check failed for an element of @a; expected Int but got Rat (2.5)',
    'the sub form too';
is-deeply @a, Array[Int].new(1, 2, 3), 'a refused splice leaves the array alone';

my $anon = Array[Int].new(1, 2);
is message({ $anon.splice(0, 1, 'x') }),
    'X::TypeCheck::Assignment: Type check failed in assignment; expected Int but got Str ("x")',
    'an array without a name';

my Int:D @d = 1, 2;
is message({ @d.splice(1, 1, Int) }),
    'X::TypeCheck::Assignment: Type check failed for an element of @d; expected Int:D but got Int (Int) (perhaps Nil was assigned to a :D which had no default?)',
    'a type object into a :D array';

@a.splice(1, 0, 9);
throws-like { @a[1] = 'x' }, X::TypeCheck::Assignment, 'an inserted element is checked on a later assignment';
is-deeply @a, Array[Int].new(1, 9, 2, 3), 'and keeps its value';

my Int(Str) @c = 1, 2;
@c.splice(0, 0, '7');
is-deeply @c[0], 7, 'a coercion type coerces the inserted value';

# The range is checked before the values.
throws-like { @a.splice(9, 0, 'x') }, X::OutOfRange, 'an offset out of range wins over a wrong type';
throws-like { @a.splice('q', 0, 'x') }, X::Multi::NoMatch, 'and so does an offset of the wrong type';

# A lazy list.
my @u = 1, 2;
is message({ @u.splice(1, 0, 1 .. *) }),
    'X::Cannot::Lazy: Cannot splice in a lazy list onto a Array', 'a lazy list is refused';
is message({ @a.splice(1, 0, 1 .. *) }),
    'X::Cannot::Lazy: Cannot splice in a lazy list onto a Array[Int]', 'a typed array says its type';
my @lazy = lazy 1 .. 5;
throws-like { @u.splice(1, 0, @lazy) }, X::Cannot::Lazy, 'so is an array assigned a lazy list';
throws-like { @u.splice(9, 0, 1 .. *) }, X::OutOfRange, 'the range is checked first here too';
@u.splice(1, 0, (1 .. *).lazy, 5);
is @u.elems, 4, 'a lazy list among several values is one element';

# Native arrays.
my int @i = 1, 2;
is message({ @i.splice(0, 0, 'x') }),
    'X::AdHoc: This type cannot unbox to a native integer: P6opaque, Str', 'a Str into an int array';
is message({ @i.splice(0, 0, Nil) }),
    'X::AdHoc: Cannot unbox a type object (Nil) to int.', 'Nil into an int array';
is message({ @i.splice(0, 0, Int) }),
    'X::AdHoc: Cannot unbox a type object (Int) to int.', 'a type object into an int array';
is message({ @i.splice(0, 0, 2 ** 70) }),
    'X::AdHoc: Cannot unbox 71 bit wide bigint into native integer. Did you mix int and Int or literals?',
    'an Int that does not fit';
is-deeply @i, array[int].new(1, 2), 'the refused splices left the native array alone';
@i.splice(0, 1, True, <5>);
is @i.raku, 'array[int].new(1, 5, 2)', 'a Bool and an allomorph are stored as plain integers';
@i.splice(0, 3, [1, 2], [3]);
is @i.raku, 'array[int].new(1, 2, 3)', 'several lists each contribute their elements';

my int8 @b = 1, 2;
@b.splice(0, 1, 300);
is @b.raku, 'array[int8].new(44, 2)', 'a value wraps to the width of the element';
my uint8 @w = 1, 2;
@w.splice(0, 1, -1);
is @w.raku, 'array[uint8].new(255, 2)', 'and to its sign';

my num @f = 1e0, 2e0;
is message({ @f.splice(0, 0, 3) }),
    'X::AdHoc: This type cannot unbox to a native number: P6opaque, Int', 'an Int into a num array';
@f.splice(0, 1, 5e0);
is @f.raku, 'array[num].new(5e0, 2e0)', 'a Num is stored';

my str @s = <a b>;
is message({ @s.splice(0, 0, 3) }),
    'X::AdHoc: This type cannot unbox to a native string: P6opaque, Int', 'an Int into a str array';
@s.splice(0, 1, <5>);
is @s.raku, 'array[str].new("5", "b")', 'an allomorph is stored as its string';
