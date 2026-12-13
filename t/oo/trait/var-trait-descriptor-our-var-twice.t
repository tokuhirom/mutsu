use Test;
use nqp;

# A user variable trait that calls `$v.var` twice, reading the Scalar
# descriptor through one call and binding a custom one through the other,
# hooks the same container both times. For an `our` scalar of a package body
# the handler cannot see the variable by name, and each `$v.var` used to
# answer a fresh reference, so the descriptor never saw the initializer
# (#21984).

plan 3;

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
        @seen.push: "$!n=$result";
        $result
    }
}

multi sub trait_mod:<is>(Variable:D $v, :$hooked!) {
    nqp::bindattr($v.var, Scalar, '$!descriptor',
        Desc.new(:descriptor(nqp::getattr($v.var, Scalar, '$!descriptor')), :n($v.name)));
}

module M { our $in is hooked = 3; }
my $x is hooked = 1;
{ my $y is hooked = 2 }

ok @seen.grep('$in=3'), 'the package body `our` scalar sees its initializer';
ok @seen.grep('$x=1'), 'a unit-level `my` scalar sees its initializer';
ok @seen.grep('$y=2'), 'a block `my` scalar sees its initializer';
