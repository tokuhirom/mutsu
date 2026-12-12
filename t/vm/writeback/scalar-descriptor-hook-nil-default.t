use Test;
use nqp;

# Assigning Nil to a Scalar with a custom descriptor (ADR-20492) hands the Nil
# to the descriptor protocol, which stores `$desc.default` (#21330).

plan 6;

my @seen;
class H {
    has Mu $.d;
    method of { Mu }
    method default { 'dflt' }
    method dynamic { 0 }
    method name { 'hx' }
    method next { self }
    method assigned(Mu $r is raw) is raw { @seen.push: $r.raku; $r }
}
multi trait_mod:<is>(Variable $v, :$h!) {
    my Mu $var := $v.var;
    nqp::bindattr($var, Scalar, '$!descriptor',
        H.new(d => nqp::getattr($var, Scalar, '$!descriptor')));
}

my $w is h = 1;
$w = Nil;
is $w, 'dflt', 'a Nil assigned to a top-level hooked scalar stores $desc.default';
is-deeply @seen, ['1', '"dflt"'], 'assigned sees the default, not Any';

@seen = ();
sub f { my $x is h = 2; $x = Nil; $x }
is f(), 'dflt', 'a routine lexical too';
is-deeply @seen, ['2', '"dflt"'], '... through the same protocol';

@seen = ();
my $y is h = 3;
$y = 4;
is $y, 4, 'a defined value is stored as is';
is-deeply @seen, ['3', '4'], '... and assigned sees it';
