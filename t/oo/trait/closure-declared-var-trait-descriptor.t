use v6;
use nqp;
use Test;

# A variable trait that binds a custom Scalar `$!descriptor` hooks a `my`
# declared in a closure that is called later, not only in a bare block run
# in place (#21532). Each call's fresh container takes the descriptor, as
# rakudo clones the container with its descriptor per closure clone.

plan 6;

my @log;

class Hook {
    has Mu $.d;
    method of { Mu }
    method default { Any }
    method dynamic { 0 }
    method name { 'hooked' }
    method next { self }
    method assigned(Mu $r is raw) is raw { @log.push: $r; $r }
}

multi trait_mod:<is>(Variable $v, :$hooked!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, '$!descriptor',
        Hook.new(d => nqp::getattr($var, Scalar, '$!descriptor')));
}

{ my $a is hooked = 1; }
is-deeply @log, [1], 'a bare block run in place';

sub run(&go) { go }
run { my $b is hooked = 2; };
is-deeply @log, [1, 2], 'a block passed to a sub and called there';

my &c = { my $c is hooked = 3; };
c();
c();
is-deeply @log, [1, 2, 3, 3], 'a stored block, called twice';

sub f { my $d is hooked = 4; }
f();
is-deeply @log, [1, 2, 3, 3, 4], 'a sub';

my &later;
&later = { my $e is hooked = 5; $e = 6; };
later();
is-deeply @log, [1, 2, 3, 3, 4, 5, 6], 'every store into the closure-declared container';

my &tw = -> $x { my $t is hooked = $x * 10; };
tw(7);
is-deeply @log, [1, 2, 3, 3, 4, 5, 6, 70], 'a pointy block with a parameter';
