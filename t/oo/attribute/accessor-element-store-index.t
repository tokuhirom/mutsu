use Test;

# An element store through an accessor converts its `[ ]` subscript as a store
# into a named array does: a string or a non-integer number names the element
# its Int does, and `*-1` counts from the end.

plan 23;

class P { has @.a = 1, 2, 3; has $.s is rw; has %.h = a => 1; has Int @.i = 1, 2, 3 }

sub after(&store) { my $p = P.new; store($p); $p.a.raku }

is after({ .a["1"] = 5 }), '[1, 5, 3]', 'a string index';
is after({ .a["1.5"] = 5 }), '[1, 5, 3]', 'a string index that is no integer';
is after({ .a[1.5] = 5 }), '[1, 5, 3]', 'a Rat index';
is after({ .a[True] = 5 }), '[1, 5, 3]', 'a Bool index';
is after({ .a["1"]++ }), '[1, 3, 3]', '++ with a string index';
is after({ .a["1"] += 5 }), '[1, 7, 3]', '+= with a string index';
{
    my $n = 3;
    is after({ .a[$n / 2]++ }), '[1, 3, 3]', '++ with a computed Rat index';
    is after({ .a[$n / 2] ~= 4 }), '[1, "24", 3]', '~= with a computed Rat index';
}
{
    my $i = 1;
    is after({ .a[$i] = 5 }), '[1, 5, 3]', 'a variable index';
    is after({ .a[$i, 2] = 7, 8 }), '[1, 7, 8]', 'a slice with a variable index';
}
is after({ .a["0", 1.5] = 7, 8 }), '[7, 8, 3]', 'a slice of a string and a Rat';
is after({ .a[0 .. 1] = 7, 8 }), '[7, 8, 3]', 'a Range slice';
is after({ .a[*-1] = 5 }), '[1, 2, 5]', '*-1';
is after({ .a[*-1]++ }), '[1, 2, 4]', '++ with *-1';
is after({ .a[*-1, 0] = 7, 8 }), '[8, 2, 7]', 'a slice with *-1';
is after({ .a[*] = 7, 8, 9 }), '[7, 8, 9]', '*';
is after({ .a[1 .. *] = 7, 8 }), '[1, 7, 8]', 'an open Range';

{
    my $p = P.new;
    $p.s["1"] = 5;
    is $p.s.raku, '$[Any, 5]', 'an undefined attribute becomes an Array';
}
{
    my $p = P.new;
    $p.h{"1.5"} = 5;
    is $p.h<1.5>, 5, 'a { } subscript stays the string';
}
throws-like { P.new.a["b"] = 5 }, X::Str::Numeric, 'a string that is no number';
throws-like { my $n = 3; P.new.i[$n / 2] = "x" }, X::TypeCheck, 'the element type is checked';

# `my ()` declares nothing and is the empty list.
is-deeply (do { my () }), (), 'the value of my ()';
{
    sub f { my () }
    is-deeply f(), (), 'my () as the last statement of a sub';
}
