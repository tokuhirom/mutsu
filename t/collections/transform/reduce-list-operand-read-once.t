use Test;

plan 24;

# The single-argument rule reads the elements of a reduction's operand once: a
# list that is its only element is one value (#23470).
is ([+] ((1, 2),)), 2, 'a list in a one-element list is one number';
is ([*] ((3, 4),)), 2, 'for `*` too';
is ([+] ((1..5),)), 5, 'and for a range';
is ([+] (1, 2)), 3, 'a list is the list to reduce';
is ([+] (1, 2), |()), 2, 'one argument left beside an empty slip';
is-deeply ([,] ((1, 2),)), ((1, 2),), '[,] keeps it';
is-deeply ([\+] ((1, 2),)).List, ((1, 2),), 'so does a triangle reduction';
sub f() { ((1, 2),) }
is ([+] f()), 2, 'a list a routine returns';
is ([+] ((1, 2),).map({ $_ })), 2, 'a mapped list';
is ([==] ((1, 2),)), True, 'one value chains with nothing';
is ([x] ((1, 2),)), '1 2', 'the one-argument form of `x`';
is ([&&] ((1, 2),)).elems, 2, 'of `&&`';
is-deeply ([...] ((1, 5),)).List, (1, 5), 'of `...`';
sub infix:<foo>($a, $b) { "$a-$b" }
dies-ok { [foo] ((1, 2),) }, 'an operator that needs two arguments';

# These read the elements of a list they are given.
is ([max] ((1, 5),)), 5, 'max';
is ([min] ((3, 2, 4),)), 2, 'min';
is-deeply ([Z] ((1, 2),)).List, ((1, 2),), 'Z';
is-deeply ([Z+] ((1, 2),)).List, (3,), 'Z+';
is-deeply ([X~] ((1, 2),)).List, ('12',), 'X~';
is-deeply ([(|)] ((1, 2),)), set(1, 2), 'a set operator';
is-deeply ([(&)] ((1, 2),)), set(), 'another';
is ([andthen] ((3, 2, 4),)), 4, 'andthen';
is ([orelse] ((3, 2, 4),)), 3, 'orelse';
is ([~] ((1, 2),)), '12', 'and `~` joins';
