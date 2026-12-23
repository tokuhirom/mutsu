use Test;

# `List.new` is a `**@` slurpy over raw arguments: the List holds the
# container of every variable it is given, as the literal `(1, $v)` does.
plan 10;

{
    my $a = 2;
    my $l := List.new(1, $a);
    $l[1] = 42;
    is $a, 42, 'an element is the variable passed';
    dies-ok { $l[0] = 5 }, 'a bare value stays immutable';
    is-deeply $l, (1, 42), 'the List renders its values';
}
{
    my $l := List.new(1, my $q = 2);
    $l[1] = 7;
    is $q, 7, 'a declaration in the argument list';
    my $m := List.new(1, my $ = 2);
    lives-ok { $m[1] = 8 }, 'an anonymous declaration';
    is $m[1], 8, '... takes the store';
}
{
    my $a = 1;
    my $l := List.new: $a, 2;
    $a = 9;
    is $l[0], 9, 'the colon form sees a later assignment';
}
{
    sub f($p) { my $l := List.new(1, $p); $l[1] = 3 }
    dies-ok { f(1) }, 'a readonly parameter is no container';
}
{
    my $a = [1, 2];
    is List.new($a).raku, '($[1, 2],)', 'an array in a scalar is one item';
    class Taker { method o(**@a) { @a.raku } }
    is Taker.o(my $ = [1, 2]), '[[1, 2],]', 'an anonymous declaration to a user method is not itemized twice';
}
