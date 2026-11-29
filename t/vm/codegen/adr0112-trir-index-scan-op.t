# TRIR runs an index-driven codepoint scan as one op (#8673):
# `++$i < elems($codes)`, `$code = atpos_i($codes, $i)`, then tests of `$code`
# that lead back to the loop head (JSON::Fast's `str-escape` shape). The fused
# `IndexScanRun` goes round while the codepoint would walk the tests back, and
# leaves for the tests or the loop exit exactly where the six ops would.
#
# The fixture escapes strings with every path through the tests: plain ASCII,
# each escaped character, a control character, a non-ASCII letter (outside
# the ASCII mask, so it walks the tests one by one), an astral character, the
# empty string, and an escape at the start and at the end.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo), and
# the routine carries the fused op.

use Test;

plan 4;

my $fixture = q:to/RAKU/;
    use nqp;
    sub esc(\text) {
        my $codes := text.NFD;
        my int $i = -1;
        my $out = '';
        nqp::while(
          nqp::islt_i(++$i, nqp::elems($codes)),
          nqp::if(
            nqp::isle_i((my int $code = nqp::atpos_i($codes, $i)), 92)
              || nqp::isge_i($code, 128),
            nqp::if(
              nqp::isle_i($code, 31),
              ($out = $out ~ '<c' ~ $code ~ '>'),
              nqp::if(
                nqp::iseq_i($code, 34),
                ($out = $out ~ '<q@' ~ $i ~ '>'),
                nqp::if(
                  nqp::iseq_i($code, 92),
                  ($out = $out ~ '<b@' ~ $i ~ '>'),
                  nqp::if(
                    nqp::isge_i($code, 0x10000),
                    ($out = $out ~ '<astral>')
                  )
                )
              )
            )
          )
        );
        $out ~ '|' ~ $i
    }
    for ^2 {
        say (esc('plain text'), esc('a"b'), esc('\\x'), esc("t\tn\n"), esc('café'),
             esc("x\x[1F600]y"), esc(''), esc('"start'), esc("end\\\\")).join(' ');
    }
    RAKU

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, '-e', $fixture, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on, $on-err) = transcript({ MUTSU_TRIR_DUMP => 'ops' });
my ($off) = transcript({ MUTSU_TRIR => 'off' });

is $on, q:to/END/ x 2, 'every path through the tests';
    |10 <q@1>|3 <b@0>|2 <c9><c10>|4 |5 <astral>|3 |0 <q@0>|6 <b@3>|4
    END
is $on, $off, 'TRIR and the untyped path agree';
ok $on-err.lines.first(*.starts-with('trir: esc accepted')), 'the scanner is accepted into TRIR'
    or diag $on-err;
ok $on-err.contains('IndexScanRun'), 'its loop head is one op'
    or diag $on-err;
