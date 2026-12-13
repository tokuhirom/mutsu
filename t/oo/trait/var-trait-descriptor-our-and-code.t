use Test;
use nqp;

# A user variable trait that binds a custom Scalar descriptor sees the
# declaration's initializer through `assigned`, for an `our` scalar (at the
# top level and in a package body, with `$*SCOPE` 'our') and for a `&`
# variable at the unit level, as for a plain `my $x` (ADR-20492, #21870).

plan 9;

my @seen;
my %scope;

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
    %scope{$v.name} = $*SCOPE;
    nqp::bindattr($var, Scalar, '$!descriptor',
        Desc.new(:descriptor(nqp::getattr($var, Scalar, '$!descriptor')), :n($v.name)));
}

my &code is hooked = { 42 };
ok @seen.first(*.key eq '&code').value ~~ Block, 'a unit-level & variable sees its initializer';
is code(), 42, 'and still calls';

our $top is hooked = 1;
is @seen.first(*.key eq '$top').value, 1, 'a top-level our scalar sees its initializer';
is %scope<$top>, 'our', 'its handler reads $*SCOPE as our';
$top = 2;
is @seen.grep(*.key eq '$top').elems, 2, 'a later assignment is seen too';
is $GLOBAL::top, 2, 'the package variable holds the value';

module M { our $in is hooked = 3; }
is @seen.first(*.key eq '$in').value, 3, 'an our scalar in a package body sees its initializer';
is $M::in, 3, 'and holds it';

module { our $anon is hooked = 4 }
is @seen.first(*.key eq '$anon').value, 4, 'so does one in an anonymous module';
