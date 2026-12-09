use Test;

# A user subclass of `Exception` answers the methods it does not declare from
# `Exception`'s rows (ADR-11276 §9.231): `.backtrace` is `Nil` before `.throw`
# stamps one, a `Backtrace` after, and a class's own method still wins.

plan 9;

class E is Exception { }
class F is Exception { method backtrace { "mine" } }
class G is E { }

ok E.new.backtrace === Nil, 'an unthrown subclass instance has no backtrace';
ok G.new.backtrace === Nil, 'a grandchild of Exception answers too';

try { E.new.throw }
isa-ok $!.backtrace, Backtrace, 'a thrown subclass instance has a Backtrace';
ok $!.backtrace.defined, 'the thrown backtrace is defined';

my $m = 'backtrace';
ok E.new."$m"() === Nil, 'a dynamic name reaches the same row';

is F.new.backtrace, 'mine', "the subclass's own backtrace wins";
is E.new.can('backtrace').elems, 1, '.can sees backtrace on the subclass';

try { G.new.throw }
isa-ok $!.backtrace, Backtrace, 'a thrown grandchild has a Backtrace';

class H is Exception { has $.backtrace = 'attr' }
is H.new.backtrace, 'attr', 'an accessor of the subclass wins';
