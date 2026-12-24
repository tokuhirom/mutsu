use v6.e.PREVIEW;
use Test;

# 6.e semantics of the pseudo-packages and of the numeric functions outside
# their real domain (#23501).

plan 45;

sub kind(\v) {
    my $kind = v ~~ Failure ?? v.exception.^name !! v;
    v.so if v ~~ Failure;
    $kind
}

# MY:: holds the names of its own block only.
{
    my $x = 14;
    my @x = 14, 15;
    my sub x { 14 }
    my class A1 { method pies { 14 } }
    is $MY::x, 14, '$MY::x of the own block';
    is MY::<$x>, 14, 'MY::<$x> of the own block';
    is @MY::x[0], 14, '@MY::x of the own block';
    is &MY::x(), 14, '&MY::x of the own block';
    is MY::A1.pies, 14, 'MY::A1 of the own block';
    {
        is kind($MY::x), 'X::NoSuchSymbol', '$MY::x of an outer block';
        is kind(MY::<$x>), 'X::NoSuchSymbol', 'MY::<$x> of an outer block';
        is kind(MY::<@x>), 'X::NoSuchSymbol', 'MY::<@x> of an outer block';
        is kind(&MY::x), 'X::NoSuchSymbol', '&MY::x of an outer block';
        is kind(MY::<&x>), 'X::NoSuchSymbol', 'MY::<&x> of an outer block';
    }
}
sub calls-own(&c) { &MY::c() }
is calls-own({ 4 }), 4, '&MY::c of a parameter';
is kind(&MY::say), 'X::NoSuchSymbol', 'a routine of the setting is not in MY::';

# DYNAMIC:: and CALLERS:: see dynamic variables only, on every call.
sub of-callers { CALLERS::<$sym> }
sub of-dynamic { DYNAMIC::<$sym> }
{
    my $sym = 42;
    is kind(of-callers), 'X::Symbol::NotDynamic', 'CALLERS:: of a plain variable';
    is kind(of-dynamic), 'X::Symbol::NotDynamic', 'DYNAMIC:: of a plain variable';
}
for 42, 'text', 0 -> $v {
    my $sym is dynamic = $v;
    is of-callers, $v, "CALLERS:: of a dynamic variable ($v)";
    is of-dynamic, $v, "DYNAMIC:: of a dynamic variable ($v)";
    is of-dynamic, $v, "DYNAMIC:: of a dynamic variable, called again ($v)";
}

# An EVAL'd program is of the language version of the program that runs it.
{
    use MONKEY-SEE-NO-EVAL;
    ok EVAL('sqrt(-1)') === i, 'sqrt(-1) in an EVAL';
    nok EVAL('(1 .. 0).Bool'), 'an empty range in an EVAL';
}

# A range is true when it has an element.
nok (1 .. 0).Bool, '1 .. 0';
ok (1 .. 1).Bool, '1 .. 1';
nok (1 ^..^ 2).Bool, '1 ^..^ 2';
ok ('a' .. 'b').Bool, 'a string range';

# Complex answers outside the real domain.
is-approx log(-1), i * pi, 'log(-1)';
is-approx (-1).log, i * pi, '(-1).log';
is-approx log(-e), 1 + i * pi, 'log(-e)';
is-approx log10(-10), 1 + i * pi / log(10), 'log10(-10)';
is-approx log2(-8), 3 + i * pi / log(2), 'log2(-8)';
is-approx log(-8, 2), 3 + i * pi / log(2), 'log(-8, 2)';
is-approx (-8).log(2), 3 + i * pi / log(2), '(-8).log(2)';
is-approx exp(log(-3)), -3 + 0i, 'exp(log(-3))';
is sqrt(-4), 2i, 'sqrt(-4)';
is (-4).sqrt, 2i, '(-4).sqrt';
is-approx sqrt(-2), i * sqrt(2), 'sqrt(-2)';
is-approx sqrt(-2) ** 2, -2 + 0i, 'sqrt(-2) ** 2';
is-approx atanh(2), log((1 + 2) / (1 - 2)) / 2, 'atanh(2)';
isa-ok atanh(2), Complex, 'atanh(2) is Complex';
isa-ok atanh(0.5), Num, 'atanh(0.5) is Num';
isa-ok log(2), Num, 'log(2) is Num';
