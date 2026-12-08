use Test;

# An `is Range` subclass with its own `iterator` lists through it, and one
# with its own `list` reads `join`/`Array`/... from it, with or without
# arguments and from a variable or a temporary: the receiver-state rule of
# `receiver_step::general_entry_owns` answers every entry (ADR-11276 §9.217).

plan 10;

class R is Range { method iterator { (7, 8).iterator } }
my $r = R.new(1, 3);
is $r.join, '78', 'own iterator: .join';
is $r.join(','), '7,8', 'own iterator: .join with a separator';
is-deeply $r.list, (7, 8), 'own iterator: .list';
is-deeply $r.Array, [7, 8], 'own iterator: .Array';
is R.new(1, 3).join('|'), '7|8', 'own iterator: on a temporary';

class S is Range { method list { (4, 5) } }
my $s = S.new(1, 3);
is $s.join, '45', 'own list: .join';
is $s.join('-'), '4-5', 'own list: .join with a separator';
is-deeply $s.Array, [4, 5], 'own list: .Array';
is $s.pick(2).elems, 2, 'own list: .pick';
is S.new(1, 3).join('+'), '4+5', 'own list: on a temporary';
