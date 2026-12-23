use Test;

# `my Int $x is default(3) = ...` checks and coerces its initializer as a
# declaration without the trait does; only a `Nil` becomes the default (#23282).

plan 21;

my $str = "a";
throws-like { my Int $x is default(3) = $str }, X::TypeCheck::Assignment, 'a Str into an Int';
throws-like { my UInt $x is default(3) = -1 }, X::TypeCheck::Assignment, 'a negative UInt';
throws-like { my Int $x is default(3) = Any }, X::TypeCheck::Assignment, 'a wrong type object';
throws-like { my Int:D $x is default(3) = Int }, X::TypeCheck::Assignment, 'a type object into :D';
throws-like { our Int $our-x is default(3) = $str }, X::TypeCheck::Assignment, 'an our variable';
throws-like { state Int $x is default(3) = $str }, X::TypeCheck::Assignment, 'a state variable';
throws-like { my Int @a is default(3) = 1, $str }, X::TypeCheck::Assignment, 'an array element';
throws-like { my Int ($x, $y) is default(3) = 1, $str }, X::TypeCheck::Assignment, 'a list declaration';
{
    my subset Pos of Int where * > 0;
    throws-like { my Pos $x is default(3) = -1 }, X::TypeCheck::Assignment, 'a subset';
}
{
    my Int() $x is default(3) = "5";
    is-deeply $x, 5, 'a coercion type coerces';
}
sub nothing() { Nil }
{
    my Int $x is default(3) = nothing;
    is $x, 3, 'a Nil becomes the default';
    $x = 5;
    is $x, 5, '... of a variable that takes its type';
    throws-like { $x = $str }, X::TypeCheck::Assignment, '... and refuses another';
    $x = Nil;
    is $x, 3, '... and goes back to the default';
}
{
    my Int:D $x is default(3) = nothing;
    is $x, 3, 'also with :D';
    my Int:D $y is default(4);
    is $y, 4, '... and without an initializer';
}
{
    my Int $x is default(3) = Int;
    is-deeply $x, Int, 'its own type object is a value';
}
{
    my Int @a is default(3) = 1, Nil;
    is-deeply @a.List, (1, 3), 'a Nil element';
    my Int @b is default(3) = 1..2;
    is @b[5], 3, 'an array keeps its default';
}
{
    my Int() $x is default("7");
    is-deeply $x, 7, 'the default itself is coerced';
    my Int $y is default(7);
    is-deeply $y, 7, 'a default that fits needs no coercion';
}
