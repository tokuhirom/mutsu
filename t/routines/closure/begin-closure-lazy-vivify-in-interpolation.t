use Test;

# A read inside a string interpolation block `"{...}"` is a first touch of a
# scope variable that takes its static cell's value lazily (ADR-21236,
# #21916): a BEGIN-time closure's later write is not seen by the scope. Each
# row runs as its own program; every expectation is what rakudo 2026.11
# prints.

plan 3;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

for (
    q⦃my $h; { my $u; BEGIN { $h = { $u = 3 } }; say "{$u // 'none'}"; $h(); say $u }⦄,
        q⦃none
(Any)
⦄, 'say of an interpolated read',
    q⦃my $h; { my $u; BEGIN { $h = { $u = 3 } }; my $s = "{$u // 'none'}"; $h(); say $s, ' ', $u }⦄,
        q⦃none (Any)
⦄, 'an interpolated read in an initializer',
    q⦃my $h; { my $u; BEGIN { $h = { $u = 3 } }; $h(); say "{$u}"; say $u }⦄,
        q⦃3
3
⦄, 'the closure writes before the interpolated read',
) -> $code, $out, $row {
    is run-code($code), $out, "row $row";
}
