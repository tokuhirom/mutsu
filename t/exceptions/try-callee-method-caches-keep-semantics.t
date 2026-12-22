use Test;

# A routine merely CALLED from a `try` keeps its method-site caches, planned
# calls and specialized bodies (#22988): `try` fatalizes only the calls
# written in its own body, so nothing a cache skips depends on it. Each row
# runs its calls often enough for the caches to arm, and was checked
# against `raku`.

plan 9;

class Acc {
    has $.n = 0;
    method bump($by) { $!n += $by; self }
    method soft { my $x = "Inf".Int; $!n + ($x.defined ?? 1 !! 0) }
    method maybe($i) { $i %% 3 ?? fail("three") !! $i }
}

sub drive(Acc $a, Int $k) {
    my $sum = 0;
    for ^$k -> $i {
        $a.bump(1);
        $sum += $a.soft;
    }
    $sum
}

{
    my $a = Acc.new;
    my $r = try { drive($a, 3000) };
    is $r, (1..3000).sum, 'planned calls in a routine called from try return the same values';
    nok $!.defined, '... and a Failure the callee stores stays soft';
    is $a.n, 3000, '... and every call ran once';
}

sub collect(Acc $a, Int $k) {
    my @ok;
    for ^$k -> $i {
        my $v = $a.maybe($i);
        @ok.push($v) if $v.defined;
    }
    @ok.elems
}

{
    my $r = try { collect(Acc.new, 3000) };
    is $r, 2000, 'a Failure returned to a routine called from try stays soft';
    nok $!.defined, '... so the try catches nothing';
}

{
    my $a = Acc.new;
    for ^3000 { try { $a.bump(1) } }
    is $a.n, 3000, 'a method called in the try body itself runs every time';
}

{
    my $a = Acc.new;
    my $caught = 0;
    for ^3000 -> $i { try { my $v = $a.maybe($i) }; $caught++ if $! }
    is $caught, 1000, 'a Failure stored in the try body itself is still thrown';
}

{
    my $a = Acc.new;
    my $sum = 0;
    for ^3000 { $a.bump(1); try { $sum += $a.soft } }
    is $sum, (1..3000).sum, 'a method called in the try body keeps a Failure it stores soft';
    nok $!.defined, '... so the try catches nothing';
}
