# TRIR's typed forms of `nqp::index`, `nqp::strtocodes`, `nqp::strfromcodes`
# and `nqp::p6scalarwithvalue` (#8673): their operands come straight off the
# banks instead of through the generic `nqp::` dispatch, and each body is the
# one the `nqp::` table runs.
#
# The fixture covers `index` found, absent, from an offset, past the end,
# before the start, on a non-ASCII haystack and with a multi-character
# needle; JSON::Fast's string-slice round trip through a fresh `NFD`
# (ASCII, composed and empty); a target refilled rather than appended to;
# and values bound into a Hash's storage through `p6scalarwithvalue` (a
# Bool, an Array that comes back itemized, a Str).
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo),
# and every routine is accepted and carries the typed ops.

use Test;

plan 6;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-str-value-ops.raku').Str;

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
    index => -1 2 5 -1 -1 5 4
    round-trip => 18:lib/Mod/N1.rakumod 5:élan 0:
    refill => 6/2
    hash => Bool::True $[1, 2] "x" 2 a,b,c
    END

my @routines = <find round-trip refill build-hash>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines);
is-deeply @accepted.sort.List, @routines.sort.List, 'every routine is accepted into TRIR'
    or diag $on-err;

my %count = <IndexS StrToCodesS StrFromCodesS P6ScalarWithValueS>.map(-> $op { $op => +$on-err.lines.grep(*.contains($op)) });
ok %count<IndexS> == 1 && %count<StrToCodesS> == 3 && %count<StrFromCodesS> == 1
    && %count<P6ScalarWithValueS> == 3, 'the ops take their typed forms'
    or diag %count.raku ~ "\n$on-err";
