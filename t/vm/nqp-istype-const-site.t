use v6;
use Test;
use nqp;

# `nqp::istype(EXPR, Type)` with a constant type operand compiles to a site
# that keeps the type-check memo's answer per built-in receiver kind. One
# site sees many receiver kinds here (more than it has ways), every answer
# is asked repeatedly, and the shapes the site does not serve (instances,
# type objects, containers, Proxy, a computed type operand) must agree with
# the general op.

plan 18;

sub kinds(\v) {
    join '', map { $_ ?? 1 !! 0 },
        nqp::istype(v, Bool), nqp::istype(v, Int), nqp::istype(v, Str),
        nqp::istype(v, Numeric), nqp::istype(v, Cool), nqp::istype(v, Positional),
        nqp::istype(v, Associative), nqp::istype(v, Any);
}

my @values = True, 42, 'x', 1.5e0, 3/4, <1+2i>, [1, 2], (1, 2), { a => 1 }, 2**70;
my @want = '11011001 01011001 00101001 00011001 00011001 00011001 00001101 00001101 00001011 01011001'.words;

my @got;
for ^3 {
    @got = @values.map({ kinds($_) });
}
is @got.join(' '), @want.join(' '), 'answers per receiver kind, after repeats and evictions';

# Mixed order exercises the per-site ways in a different sequence.
my @rev = @values.reverse.map({ kinds($_) }) for ^2;
is @rev.join(' '), @want.reverse.join(' '), 'answers in reverse order';

class Point { has $.x }
role Tagged { }
class TPoint is Point does Tagged { }
for ^2 {
    ok  nqp::istype(Point.new, Point), 'instance of its class';
    ok  nqp::istype(TPoint.new, Point), 'instance of a subclass';
    ok  nqp::istype(TPoint.new, Tagged), 'instance doing a role';
    nok nqp::istype(Point.new, Tagged), 'instance not doing a role';
}
ok  nqp::istype(Int, Numeric), 'type object against a role';
nok nqp::istype(Str, Int), 'type object against another class';

my $c = 42;
ok nqp::istype($c, Int), 'scalar container is decontainerized';

my $p = Proxy.new(FETCH => -> $ { 'fetched' }, STORE => -> $, $ { });
ok nqp::istype($p, Str), 'a Proxy is fetched before the check';

my $flag = True;
ok nqp::istype(5, $flag ?? Int !! Str), 'a computed type operand';
my $t = Str;
nok nqp::istype(5, $t), 'a variable type operand';

my $b = Bool::False;
ok nqp::istype($b, Bool), 'a False Bool is a Bool';
ok nqp::istype(Nil, Nil), 'Nil against Nil';
