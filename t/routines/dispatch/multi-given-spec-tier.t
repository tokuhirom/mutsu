# `do given` over types in a compiled body, in a program with no code that
# could leave a clause early (ADR-23196 C3): the multi forwards its arguments
# by name from a clause.
#
# `use Test` turns the direct sub calls of compiled bodies off, so this file
# prints its own TAP. Every shape runs often enough for its body to be compiled.
my $n = 0;
sub check($got, $want, $what) {
    $n++;
    say ($got eqv $want ?? 'ok' !! 'not ok') ~ " $n - $what";
    note "# got {$got.raku}, expected {$want.raku}" unless $got eqv $want;
}
sub many(&c) { my $last; $last = c() for ^300; $last }

proto sub basis(|) {*}
multi sub basis(UInt:D $d, UInt:D $i, $x, :$knots is copy = Whatever) {
    return do given $x {
        when Numeric:D { value(:$d, :$i, :$x, :$knots) }
        when Whatever { 'whatever' }
        default { die 'not a number' }
    }
}
proto sub value(|) {*}
multi sub value(UInt:D :$d!, :$knots is copy = Whatever, UInt:D :$i!, Numeric:D :$x!) {
    if $knots.isa(Whatever) { $knots = [1, 2] }
    $d + $i + $x + $knots.elems
}

my @k = 1, 2, 3;
check many({ basis(3, 2, 1.5, knots => @k) }), 9.5, 'the first clause forwards by name';
check many({ basis(3, 2, 1.5) }), 8.5, 'with the default of the named parameter';
check many({ basis(3, 2, Whatever) }), 'whatever', 'the second clause';
check (try { basis(3, 2, 'q'); 'lived' }) // $!.message, 'not a number', 'the default dies';
my @f = (^4).map(-> $i { -> $x { basis(3, $i, $x, :knots(@k)) } });
check many({ @f[2](1.5) }), 9.5, 'called from a closure';
check (basis(1, 1, 1), basis(1, 1, Whatever), basis(1, 1, 2e0)).join(' '), '5 whatever 6', 'mixed after compiling';

sub computes($x) { my $r = do given $x { when Int { $x + 1 }; when Str { 's' }; default { 0 } }; $r ~ '!' }
check many({ computes(3) }), '4!', 'a clause that computes, its value used afterwards';
check many({ computes('a') }), 's!', 'the next clause';
check many({ computes(1.5) }), '0!', 'the default';

say "1..$n";
