# The loops the TRIR peephole pass runs as one op (`peephole_copy_loop.rs`,
# #8673): JSON::Fast's `unjsonify-string` shape (shift a codepoint, test it
# against constants, push it, loop while the source is not empty) as
# `ShiftCopyRun`, and its `nom-ws` shape (advance an `int $pos is rw` while
# a table says the codepoint is whitespace) as `ScanAtPosIRef`.
#
# The fixture covers a `Uni` source copied in whole runs, escapes and an
# error arm that leave the loop and come back, an empty source, a source
# longer than one batch, non-ASCII codepoints (which the loop's ASCII mask
# does not answer), a native int list source and a sized signed slot
# (both copied one codepoint at a time), and a scan that stops at a word, at
# the end of the text, or never starts.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo),
# every routine is accepted, and the fused ops are really there.
use Test;

plan 6;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-copy-loops.raku').Str;

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_TRIR_DUMP => 'ops' });
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean with TRIR on'
    or diag "stderr was:\n$on-err";
is $off-code, 0, 'the fixture runs clean with TRIR off'
    or diag "stderr was:\n$off-err";
is $on-out, $off-out, 'TRIR and the untyped path agree';

# The fixture runs its calls twice.
is $on-out, q:to/END/ x 2, 'the transcript carries the expected answers';
    plain => "lib/Mod/N1.rakumod" tabs=0 left=0
    escapes => "\na\tb\\\\c\n" tabs=0 left=0
    tabs => "abc" tabs=3 left=0
    empty => "" tabs=0 left=0
    long => 238
    non-ascii => "élan\\nüñ" tabs=1 left=0
    list => 1,2,1003,4,1005,32,108,101,102,116,61,48
    wrap => 1,44,2
    words => foo|bar|baz end=16
    no-ws => x end=1
    all-ws =>  end=4
    END

my @routines = <unescape unescape-list wrap-copy skip-ws>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines);
is-deeply @accepted.sort.List, @routines.sort.List, 'every loop routine is accepted into TRIR'
    or diag $on-err;

my $copies = +$on-err.lines.grep(/ 'ShiftCopyRun' /);
my $scans = +$on-err.lines.grep(/ 'ScanAtPosIRef' /);
ok $copies == 3 && $scans == 1, 'the three copy loops and the scan are each one op'
    or diag "ShiftCopyRun: $copies, ScanAtPosIRef: $scans\n$on-err";
