use Test;

plan 11;

# `@p >>[&f]<< @q` stores into the left side only what the function changed.
sub plus(@p, @q) { @p >>[&infix:<+>]<< @q }
is-deeply plus((1, 2), (3, 4)), (4, 6), 'a List bound to an @ parameter';
sub dwim(@p, @q) { @p <<[&infix:<+>]>> @q }
is-deeply dwim((1, 2), (3,)), (4, 5), 'the same with the dwimmy form';
sub block(@p) { my &f = -> $a, $b { $a * $b }; @p >>[&f]>> 3 }
is-deeply block((1, 2)), (3, 6), 'a block in a lexical';
sub raw(\a, \b) { a ~ b }
sub sigilless(@p, @q) { @p >>[&raw]<< @q }
is-deeply sigilless((1, 2), <a b>), ('1a', '2b'), 'a function that could write and does not';
sub hash(%h) { %h >>[&infix:<+>]>> 1 }
is-deeply hash(Map.new((a => 1))).Hash, {a => 2}, 'a Map bound to a % parameter';

# What the function does change is still stored.
sub twice(\a, \b) { a = a * b }
my @a = 1, 2, 3;
@a >>[&twice]>> 2;
is-deeply @a, [2, 4, 6], 'a function that assigns';
my %h = a => 1, b => 2;
%h >>[&twice]>> 3;
is-deeply %h, {a => 3, b => 6}, 'the same over a hash';
my @b = 1, 2;
is-deeply (@b >>[&infix:<+>]<< (1, 1)).List, (2, 3), 'an Array on the left';
is-deeply @b, [1, 2], 'and it keeps its values';

# A native array unboxes an element that something holds a reference to.
my $r = [42];
my $e := $r[0];
my int @i;
@i.splice(0, 0, @$r);
is-deeply @i.List, (42,), 'an int out of a container';
my $s = ['x'];
my $f := $s[0];
my str @s;
@s.splice(0, 0, @$s);
is-deeply @s.List, ('x',), 'a str out of a container';
