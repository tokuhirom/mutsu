use v6;
use Test;
use MONKEY-SEE-NO-EVAL;

# A sub of a block, called from a closure or an EVAL, runs in the activation
# that declared it, whichever call path takes it.

plan 14;

sub counters(Int $start) {
    my $n = $start;
    sub bump(Int:D $by) { $n = $n + $by; return $n }
    -> $by { bump($by) }
}
my @c = counters(10), counters(100);
is @c[0](1), 11, 'the first activation';
is @c[1](1), 101, 'the second has its own variable';
is @c[0](5), 16, 'and the first keeps its value';

{
    my %seen;
    sub postfix:<!>(UInt:D $n) {
        if %seen{$n}:exists { return "seen " ~ %seen{$n} }
        %seen{$n} = [*] 1 .. $n;
        return %seen{$n}
    }
    is EVAL('4!'), 24, 'an EVAL calls the operator of the block';
    is EVAL('4!'), 'seen 24', 'which writes the variable of its block';
    is EVAL('3!+2'), 8, 'inside an expression';
    throws-like { EVAL('(3e0)!') }, X::TypeCheck::Binding::Parameter,
        'an argument of another type is refused';
    is EVAL('5!'), 120, 'and the next call is unharmed';
}

{
    my $n = 'caller';
    my $base = 1;
    sub fact(Int $n) { $n <= 1 ?? $base !! $n * fact($n - 1) }
    my &go = { fact($_) };
    is go(5), 120, 'recursion through the binding';
    is $n, 'caller', 'a parameter leaves the variable of its name alone';
    $base = 2;
    is go(3), 12, 'a later write to the captured variable is seen';
}

class Box {
    has $.v;
    method adder() {
        my $extra = 1;
        sub add(Int $x) { $x + $extra + $!v }
        -> Int $x { add($x) }
    }
}
is Box.new(v => 10).adder.(5), 16, 'a sub of a method reads its attribute';

{
    my @log;
    sub note-it($x) { @log.push($x); fail 'odd' if $x % 2; $x }
    my &call = -> $x { note-it($x) };
    nok call(3).defined, 'fail answers a Failure';
    call($_) for 4, 6;
    is-deeply @log, [3, 4, 6], 'a captured array is shared';
}
