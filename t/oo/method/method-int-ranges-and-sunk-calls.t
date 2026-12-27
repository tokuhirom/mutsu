# Ranges as values, and statements that drop the result of a call, in methods
# called often enough to be compiled (ADR-22739).
use Test;

plan 22;

my @log;
class Sunk { method sink { @log.push: 'sink' } }

class C {
    has &.f is rw;
    has $.n is rw = 3;
    method upto($n)     { ^$n }
    method span($a, $b) { $a .. $b }
    method excl($a, $b) { $a ..^ $b }
    method mapped($x)   { (^self.n).map({ $_ + $x }).List }
    method drop($x)     { &!f($x); 7 }
    method drop-code($c, $x) { $c($x); 8 }
}

my $c = C.new(f => -> $x { @log.push($x); $x });
my $r;
$r = $c.upto($_) for ^400;
is $r.raku, '^399', '^$n';
is $c.upto(-2).elems, 0, 'a negative bound';
is $c.upto(2.5).List.join(','), '0,1,2', 'a Rat bound';
is $c.upto('3').List.join(','), '0,1,2', 'a Str bound';
is $c.upto(<4>).elems, 4, 'an allomorph bound';
is $c.upto(Inf).max, Inf, 'an infinite bound';
is $c.upto(True).elems, 1, 'a Bool bound';
is $c.upto(10**20).max, 10**20, 'a big bound';

$r = $c.span(2, $_) for ^400;
is $r.raku, '2..399', '$a .. $b';
is $c.span(1.5, 3).List.join(','), '1.5,2.5', 'a Rat start';
is $c.span('a', 'd').List.join, 'abcd', 'strings';
is $c.span(5, 1).elems, 0, 'an empty span';
$r = $c.excl(2, $_) for ^400;
is $r.raku, '2..^399', '$a ..^ $b';
is $c.excl(1, 1).elems, 0, 'an empty exclusive span';

$r = $c.mapped(10) for ^400;
is $r.join(','), '10,11,12', 'the source of a map';

@log = ();
$r = $c.drop($_) for ^400;
is $r, 7, 'the statement after a dropped call';
is @log.elems, 400, 'each dropped call ran once';
is @log.tail, 399, '... with its argument';

@log = ();
$c.f = -> $x { Sunk.new };
$c.drop(1) for ^3;
is @log.join(','), 'sink,sink,sink', 'a dropped object is sunk';

$c.f = -> $x { fail 'no' };
dies-ok { $c.drop(1) }, 'a dropped Failure throws';

@log = ();
$r = $c.drop-code(-> $x { @log.push($x) }, $_) for ^400;
is @log.elems, 400, 'a code parameter called and dropped';
is $r, 8, '... and the next statement';
