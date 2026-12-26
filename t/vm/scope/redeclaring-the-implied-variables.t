use Test;

# A sub has `$_`, `$/` and `$!` already. A signature that declares one of them
# again gets a worry, and the program runs. Elsewhere it is refused.

plan 11;

sub worry(Str $code) {
    my $file = $*TMPDIR.add("redeclaring-implied-{$*PID}-{$++}.raku");
    LEAVE $file.unlink;
    $file.spurt($code);
    my $proc = run $*EXECUTABLE, $file, :out, :err;
    my $out = $proc.out.slurp(:close).trim;
    $out ~ ' ' ~ $proc.err.slurp(:close).lines.grep(/ '------>' /).map({
        .subst(/ .* '------> ' /, '')
    }).join(' | ');
}

for (
    'sub f { my ($a, $_) = 1, 2; say $a, $_ }; f'
        => '12 sub f { my ($a, <HERE>$_) = 1, 2; say $a, $_ }; f',
    'sub f { my ($a, $/) = 1, 2; say $a, $/ }; f'
        => '12 sub f { my ($a, <HERE>$/) = 1, 2; say $a, $/ }; f',
    'sub f { my ($a, $!) = 1, 2; say $a, $! }; f'
        => '12 sub f { my ($a, <HERE>$!) = 1, 2; say $a, $! }; f',
    'sub f { my ($_, $a) = 1, 2; say $a, $_ }; f'
        => '21 sub f { my (<HERE>$_, $a) = 1, 2; say $a, $_ }; f',
    'sub f { state ($a, $_) = 1, 2; say $a, $_ }; f'
        => '12 sub f { state ($a, <HERE>$_) = 1, 2; say $a, $_ }; f',
    'sub f { my $_ = 3; say $_ }; f'
        => '3 sub f { my <HERE>$_ = 3; say $_ }; f',
    'my ($a, $_) = 1, 2; say $a, $_'
        => ' my ($a, $_<HERE>) = 1, 2; say $a, $_',
    '{ my ($a, $_) = 1, 2; say $a, $_ }'
        => ' { my ($a, <HERE>$_) = 1, 2; say $a, $_ }',
    'sub f { my ($a, $a) = 1, 2; say $a }; f'
        => ' sub f { my ($a, $a<HERE>) = 1, 2; say $a }; f',
    'sub f($x) { my ($a, $x) = 1, 2; say $a, $x }; f 5'
        => ' sub f($x) { my ($a, $x<HERE>) = 1, 2; say $a, $x }; f 5',
    'sub f { my ($a, $b) = 1, 2; say $a, $b }; f'
        => '12 ',
) {
    is worry(.key), .value, .key;
}
