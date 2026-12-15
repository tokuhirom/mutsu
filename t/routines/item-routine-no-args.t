use Test;

# `item()` with no arguments is an itemized empty List, as rakudo's
# `multi sub item(*@a)` gives it (#22282).

plan 6;

is item().^name, 'List', 'item() is a List';
is item().raku, '$( )', 'item() is itemized';
my @a = item();
is @a.elems, 1, 'item() is one element in list assignment';
is item(1, 2).raku, '$(1, 2)', 'several arguments stay one itemized List';
is item(5).raku, '5', 'one argument is itemized as itself';
is item(()).raku, '$( )', 'an empty List argument';
