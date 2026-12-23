use Test;
use nqp;

# A candidate that cannot take the argument used to pass the applicability
# check and lose only by its rank; it must not be a candidate at all (#23098).

plan 23;

my int $int = 5;
my uint $uint = 5;
my num $num = 5e0;

{
    multi sub u(uint $x) { 'uint' }
    multi sub u(Mu $x)   { 'Mu' }
    is u($int), 'Mu', 'an int variable is no uint argument';
    is u($uint), 'uint', 'a uint variable is';
    is u($num), 'Mu', 'a num variable is not';
    is u(5), 'Mu', 'nor is a literal';
    my &from-int  = { u($int) };
    my &from-uint = { u($uint) };
    is from-int(), 'Mu', 'a captured int variable';
    is from-uint(), 'uint', 'a captured uint variable after it at the same candidates';
}
{
    multi sub n(num $x) { 'num' }
    multi sub n(Mu $x)  { 'Mu' }
    is n($int), 'Mu', 'an int variable is no num argument';
    is n($num), 'num', 'a num variable is';
}
{
    multi sub v(Variable:D $v) { 'Variable' }
    multi sub v(Mu $x)         { 'Mu' }
    sub plain { }
    is v(&plain), 'Mu', 'a routine is no Variable';
    is v([1]), 'Mu', 'nor is an Array';
}
{
    my $buffer := nqp::create(IterationBuffer);
    $buffer.push(5);
    multi sub b(@a)                 { 'positional' }
    multi sub b(IterationBuffer $b) { 'buffer' }
    is b($buffer), 'buffer', 'an IterationBuffer is no @ argument';
    sub only(@a) { 'bound' }
    dies-ok { only($buffer) }, 'of an only sub either';
    is [$buffer].elems, 1, 'and [$buffer] holds it';
    is [$buffer][0].^name, 'IterationBuffer', 'as one item';
}

# Declared types that are not the name of a type.
{
    role Tagged { has $.tag }
    constant TaggedStr = Str but Tagged;
    multi sub c(Str:D $x)       { 'Str' }
    multi sub c(TaggedStr:D $x) { 'TaggedStr' }
    is c('a' but Tagged('t')), 'TaggedStr', 'a constant naming a composed type is narrower than its base';
    is c('a'), 'Str', 'a plain value takes the base';
}
{
    multi sub i(Numeric $) { 'Numeric' }
    multi sub i(Inf)       { 'Inf' }
    is i(Inf), 'Inf', 'a value is narrower than a role of its type';
    is i(1e0), 'Numeric', 'another value of the type takes the role';
}
{
    class Point { has $.x }
    constant Origin = Point.new(x => 0);
    multi sub p(Point:D $) { 'Point' }
    multi sub p(Origin)    { 'Origin' }
    is p(Origin), 'Origin', 'a constant value is narrower than its class';
    is p(Point.new(x => 1)), 'Point', 'another instance takes the class';
}
{
    role Box[::T = Any] {
        multi method add(::?CLASS:D: Pair:D $) { 'Pair' }
        multi method add(::?CLASS:D: T:D $)    { 'T' }
    }
    is Box.new.add((a => 1)), 'Pair', 'a Pair candidate is narrower than one of the role parameter Any';
    is Box.new.add(1), 'T', 'which takes the rest';
}
{
    multi sub l(@l)       { 'positional' }
    multi sub l(blob8 $b) { 'blob8' }
    is l(blob8.new(1)), 'blob8', 'blob8 is narrower than Positional';
}
