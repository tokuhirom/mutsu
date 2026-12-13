use Test;

# A user `is Mix`/`is Bag`/`is Set` subclass constructs, combines and refines
# like rakudo's (#21554, Clifford's `class MultiVector is Mix`).

plan 17;

# callwith from a user `new` reaches the QuantHash ancestor's constructor.
class N is Mix { multi method new(Str $s) { callwith 4 } }
is N.new("x").raku, 'N.new(4)'.EVAL.raku, 'callwith from a multi new reaches Mix.new';
class S2 is Set { method new(Str $s) { callwith $s, 'z' } }
is-deeply S2.new("y").keys.sort.List, <y z>, 'callwith from a plain new reaches Set.new';

# A bare regex `where` sets the multi candidate's `$/`.
class M is Mix {
    multi method new(Real $r) { self.new-from-pairs: 0 => $r }
    multi method new(Str $ where /^^(<[eio]>)(\d+)$$/) { callwith 1 +< $1 }
}
is M.new("e2").keys.List, (4,), 'the where regex captures are visible in the body';
is M.new(1.5){0}, 1.5, 'the other candidate';
multi g(Int $) { 'int' }
multi g(Str $ where /(\w)(\d)/) { "1=$1" }
is g("e2"), '1=2', 'a multi sub with a bare regex where';

# new-from-pairs on a subclass, and on an instance.
my $m = M.new-from-pairs(0 => 1.5, 3 => 2);
is $m.^name, 'M', 'new-from-pairs on an is Mix subclass builds the subclass';
is $m.total, 3.5, 'with the weights';
class B is Bag {}
is B.new-from-pairs("a" => 2).^name, 'B', 'and on an is Bag subclass';
is M.new(1).new-from-pairs("c" => 1).^name, 'M', 'called on an instance';
is mix("a").new-from-pairs("b" => 2).raku, mix(<b b>).raku, 'on a Mix value';

# A set operator keeps a QuantHash subclass on the left at its level.
is (M.new(1) (+) M.new(2)).^name, 'M', '(+) of two subclass instances';
is (M.new(1) (.) mix("a")).^name, 'M', 'the left operand decides';
is (mix("a") (+) M.new(1)).^name, 'Mix', 'a plain Mix on the left stays a Mix';
class S is Set {}
is (S.new("a") (|) S.new("b")).^name, 'S', 'a Set subclass union';
is (S.new("a") (+) S.new("b")).^name, 'Bag', 'a promotion to Bag builds a plain Bag';

# subset ... of ::?CLASS in a class body refines that class.
class P { method elems { 1 }; subset PP of ::?CLASS where *.elems == 1 }
ok P.new ~~ P::PP, 'an instance matches the class-body subset';
is P::PP.^refinee.^name, 'P', 'whose refinee is the class';
