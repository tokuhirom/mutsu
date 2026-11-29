use Test;

# `.NFC` / `.NFD` / `.NFKC` / `.NFKD` on a `Str` inside a routine TRIR
# accepts (#8673: JSON::Fast's `str-escape` starts with `text.NFD`). TRIR
# calls the `Str` row's handler directly, and the handler sizes the codepoint
# store once. The answers must be what the general method dispatch gives:
# ASCII, a composed letter, a compatibility ligature and the empty string,
# each normalized four ways, compared against rakudo's transcript and against
# a run with TRIR off.

plan 3;

my $fixture = q:to/RAKU/;
    use nqp;
    sub forms(\text) {
        my $d := text.NFD; my $c := text.NFC; my $kd := text.NFKD; my $kc := text.NFKC;
        $d.^name ~ ':' ~ nqp::elems($d) ~ ':' ~ nqp::strfromcodes($d).chars ~ ' '
          ~ $c.^name ~ ':' ~ nqp::elems($c) ~ ' '
          ~ $kd.^name ~ ':' ~ nqp::elems($kd) ~ ' ' ~ $kc.^name ~ ':' ~ nqp::elems($kc)
    }
    for ^2 {
        say forms('abc');
        say forms('é');
        say forms('ﬁ');
        say forms('');
    }
    RAKU

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    run($*EXECUTABLE, '-e', $fixture, :out, :%env).out.slurp(:close)
}

my $on = transcript({});
my $off = transcript({ MUTSU_TRIR => 'off' });

is $on, q:to/END/ x 2, 'each form of each string';
    NFD:3:3 NFC:3 NFKD:3 NFKC:3
    NFD:2:1 NFC:1 NFKD:2 NFKC:1
    NFD:1:1 NFC:1 NFKD:2 NFKC:2
    NFD:0:0 NFC:0 NFKD:0 NFKC:0
    END
is $on, $off, 'TRIR and the untyped path agree';
ok $on.lines.elems == 8, 'every call answered';
