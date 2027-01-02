# Forms of nqp that Selkie is written with (#26116).
use nqp;
use Test;

plan 14;

class C {
    has $.p; has Int $.i; has @.cards; has %.h;
    # An attribute that was assigned to holds a Scalar.
    method fill { $!p = 1; $!i = 2; self }
}
my $c = C.new.fill;
nqp::assign(nqp::getattr(nqp::decont($c), C, '$!p'), 5);
is $c.p, 5, 'nqp::assign to an attribute';
nqp::assign(nqp::getattr(nqp::decont($c), C, '$!i'), 7);
is $c.i, 7, '... to a typed one';
throws-like { nqp::assign(nqp::getattr(nqp::decont($c), C, '$!i'), 'x') }, X::TypeCheck::Assignment, '... which checks the type';
is $c.i, 7, '... and keeps the value';
my @a = 1, 2;
nqp::assign(@a[1], 9);
is-deeply @a, [1, 9], '... to an element';
my $s = 1;
nqp::assign($s, 4);
is $s, 4, '... to a variable';

is nqp::getattr(1.5, Rat, '$!numerator').Int, 3, 'the numerator of a Rat';
is nqp::getattr(1.5, Rat, '$!denominator').Int, 2, '... and its denominator';
is nqp::getattr(FatRat.new(1, 3), FatRat, '$!denominator').Int, 3, '... of a FatRat';
my $half = <2.5>;
is nqp::getattr(nqp::decont($half), Rat, '$!numerator').Int, 5, '... of a RatStr';

my $seq = (1..3).map(* + 1);
is-deeply $c.clone(cards => $seq).cards, [2, 3, 4], 'clone lists an itemized Seq';
my $l = (1, 2);
is $c.clone(cards => $l).cards.elems, 2, '... and a list';
my $pairs = <a b>.map({ $_ => 1 });
is-deeply $c.clone(h => $pairs).h, {a => 1, b => 1}, '... for a hash too';
is-deeply $c.cards, [], 'the original is untouched';
