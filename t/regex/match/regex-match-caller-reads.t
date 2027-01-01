# A callee may read the `$/` of the routine that calls it, so a match whose
# routine only asks for its truth still sets it (#22733).
my $n = 0;
my $failed = 0;
sub check($got, $want, $what) {
    $n++;
    $failed++ unless $got eqv $want;
    say ($got eqv $want ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got {$got.raku}, wanted {$want.raku}" unless $got eqv $want;
}
sub seen { CALLER::<$/>.Str }
class S {
    has $.s = 'abc';
    method shown { if $!s ~~ /b./ { seen() } else { 'none' } }
}
my $o = S.new;
my %seen;
%seen{$o.shown}++ for ^2500;
check %seen.keys.sort.join(','), 'bc', 'CALLER::<$/> in a callee';
say "1..$n";
exit $failed ?? 1 !! 0;
