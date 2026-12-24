use v6.d;
use Test;

# `.WALK` answers a List; `.^parents(:tree)` names every built-in parent (#23519).
plan 12;

class A { method q { 3 }; submethod s { 1 } }
class B is A { method q { 4 } }
my $w = B.WALK(:name<q>);
is $w.elems, 2, '`.elems`';
is $w.list.elems, 2, '`.list`';
ok $w ~~ List, 'a WalkList is a List';
ok $w ~~ Positional, 'and Positional';
is $w.map({ .(B) }).join(','), '4,3', '`.map` goes over the candidates';
is B.WALK(:name<nope>).elems, 0, 'no candidate';
nok B.WALK(:name<nope>), 'which is false';
is A.WALK(:name<q>, :!methods).elems, 0, '`:!methods`';
is A.WALK(:name<s>, :!submethods).elems, 0, '`:!submethods`';

is-deeply Int.^parents(:tree), [Cool, [Any, [Mu]]], 'the parents of Int';
is-deeply Array.^parents(:tree), [List, [Cool, [Any, [Mu]]]], 'the parents of Array';
class H is Hash { }
is-deeply (H.of, H.new.of), (Mu, Mu), '`.of` of a Hash subclass';
