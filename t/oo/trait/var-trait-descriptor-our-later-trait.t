use Test;
use nqp;

# A user variable trait that binds a custom Scalar descriptor onto an `our`
# scalar in a package body sees the initializer even when a later unit-level
# declaration applies a user trait too. That later trait keeps the unit's
# BEGIN work in the prologue, which splits the package body: the run-time part
# applies the trait again and must hook the package's own container, which the
# body's statements store into (#21872).

plan 5;

my @seen;

my class Desc {
    has Mu $.descriptor is built(:bind);
    has Str $.n;
    method of      { $!descriptor.of }
    method dynamic { $!descriptor.dynamic }
    method default { $!descriptor.default }
    method next    { self }
    method name    { "traced $!n" }
    method assigned(Mu $result is raw) is raw {
        @seen.push: $!n => $result;
        $result
    }
}

multi sub trait_mod:<is>(Variable:D $v, :$hooked!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, '$!descriptor',
        Desc.new(:descriptor(nqp::getattr($var, Scalar, '$!descriptor')), :n($v.name)));
}

module M { our $in is hooked = 3; }
module N { our $late is hooked; $late = 4; }
my $later is hooked = 1;

is @seen.first(*.key eq '$in').value, 3, 'a package-body our scalar sees its initializer';
is @seen.first(*.key eq '$late').value, 4, 'and a later assignment in the body';
is @seen.first(*.key eq '$later').value, 1, 'the later unit-level declaration sees its own';
$M::in = 5;
is @seen.grep(*.key eq '$in').elems, 2, 'an assignment through the package name is seen too';
is $M::in, 5, 'the package variable holds the value';
