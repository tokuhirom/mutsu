use Test;

# Small pure closures called from compiled bodies of the specializing tier
# (ADR-22739 S4): `&!f($x)` and `$f($x)` whose closure only does arithmetic on
# its parameters and calls built-in math routines run without a frame. Each
# method runs past the settle point (called in sink position, as the tier is
# entered there); the results must be those of the ordinary call, including
# the calls the frameless form declines (a Rat, a BigInt or a Str along the
# way, a routine that is not the built-in).

plan 8;

my constant N = 1500;

class Acc {
    has &.f;
    has $.sum = 0;
    method add($x) { $!sum = $!sum + &!f($x) }
    method via($g, $x) { $!sum = $!sum + $g($x) }
    method two($g, $a, $b) { $!sum = $!sum + $g($a, $b) }
}

sub expect(&f, @xs) {
    my $s = 0;
    $s = $s + f($_) for @xs;
    $s
}

{
    my &f = -> $x { sin($x) ** 2 };
    my $a = Acc.new(:&f);
    my @xs = (^N).map(* / 100e0);
    $a.add($_) for @xs;
    is-approx $a.sum, expect(&f, @xs), 'attribute closure with sin and **';
}

{
    my &g = -> $x { -$x * 3 + exp($x / 10) - sqrt(abs($x)) };
    my $a = Acc.new(f => -> $ { 0 });
    my @xs = (^N).map(* - 700);
    $a.via(&g, $_) for @xs;
    is-approx $a.sum, expect(&g, @xs), 'closure passed as an argument, Int arguments';
}

{
    # Int / Int is a Rat: the frameless form declines and the call is exact.
    my &g = -> $x { $x / 3 };
    my $a = Acc.new(f => &g);
    $a.add($_) for ^N;
    is $a.sum, expect(&g, ^N), 'Rat result stays exact';
    isa-ok $a.sum, Rat, 'the sum is a Rat';
}

{
    # An overflow to a big integer partway through.
    my &g = -> $x { $x ** 3 };
    my $a = Acc.new(f => &g);
    my @xs = |(^N), 2 ** 40;
    $a.add($_) for @xs;
    is $a.sum, expect(&g, @xs), 'big integer result';
}

{
    # A Str argument is numified by the ordinary call.
    my &g = -> $x { $x * 2 };
    my $a = Acc.new(f => &g);
    my @xs = |(^N), "21";
    $a.add($_) for @xs;
    is $a.sum, expect(&g, @xs), 'Str argument';
}

{
    my sub cos($x) { 7 }
    my &g = -> $x { cos($x) + 1 };
    my $a = Acc.new(f => &g);
    $a.add($_) for ^N;
    is $a.sum, 8 * N, 'a lexical routine hides the built-in';
}

{
    my &g = -> $p, $q { $p * $q - floor($q / 2e0) };
    my $a = Acc.new(f => -> $ { 0 });
    $a.two(&g, $_, $_ + 1) for ^N;
    my $s = 0;
    $s = $s + g($_, $_ + 1) for ^N;
    is $a.sum, $s, 'two parameters';
}
