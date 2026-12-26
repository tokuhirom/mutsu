use Test;

# `(my %h{Any} = ...)` as part of an expression keeps the types of the keys.

plan 11;

my $r = (my Int %a{Int} = 1 => 2, 3 => 4);
is-deeply $r.keys.sort.List, (1, 3), 'the keys of the value';
is-deeply %a.keys.sort.List, (1, 3), 'and of the variable';
$r{5} = 6;
is-deeply %a.keys.sort.List, (1, 3, 5), 'and one added later';
is %a.keyof, Int, 'the key type';
throws-like { $r<x> = 1 }, X::TypeCheck, 'a key of another type is refused';

sub key-types(%h) { %h.keys.map(*.^name).sort.join(' ') }
is key-types(my %b{Any} = 1 => 2, a => 3), 'Int Str', 'an argument';

sub fill(\h) { h{$_} = $_ * 2 for 1 .. 3; h }
my $g = fill my Int %c{Cool};
is-deeply $g.keys.sort.List, (1, 2, 3), 'filled by a sub with a raw parameter';
is-deeply (%c{2}:k), 2, 'the adverb :k finds the key';
is %c{3}, 6, 'and the value is there';

sub words(\h) { h{$_} = 1 for <a b>; h }
words my Int %d{Cool};
is-deeply (%d<b>:k), 'b', 'string keys too';
ok (%d<b>:exists), ':exists';
