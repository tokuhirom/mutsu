use Test;

# `undefine @a[1]` assigns `Empty` to an element that holds an Array or a Hash
# and `Nil` to any other.

plan 6;

{
    my @a = 1, [2, 3], 4;
    undefine @a[1];
    is-deeply @a[1], Empty, 'an element that holds an Array';
    is @a.elems, 3, '... stays an element';
    undefine @a[0];
    is-deeply @a[0], Any, 'an element that holds a value';
}
{
    my %h = a => { b => 1 }, c => 2;
    undefine %h<a>;
    is-deeply %h<a>, Empty, 'a value that is a Hash';
    undefine %h<c>;
    is-deeply %h<c>, Any, 'a value that is a number';
    my Int @t = 1, 2;
    undefine @t[0];
    is-deeply @t[0], Int, 'an element of a typed array';
}
