# TRIR's typed forms of `nqp::findcclass`, `nqp::findnotcclass` and
# `nqp::iscclass` (#8673): the class, offset and count come off the native
# bank instead of being boxed for the generic `nqp::` dispatch, and the body
# is the one the `nqp::` table runs (`builtins::cclass`).
#
# The fixture covers a word scan that stops and one that runs to the end,
# numeric and whitespace scans from an offset, a non-ASCII string, offsets
# past the end and before the start, a negative count, an empty string, and
# `iscclass` in and out of range. The out-of-range answers are MoarVM's: a
# start outside the string scans nothing and answers `offset + count` cut
# down to the length, which may be negative.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo),
# and every routine is accepted and carries the typed ops.
use Test;

plan 6;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-cclass-ops.raku').Str;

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
    find-not => 5 3 4 5 3 4
    find => 3 2 3 -1 3 -1 0
    is-class => 1 0 1 0 0
    word-end => 4/0 3/0 2/0
    END

my @routines = <find-not find is-class word-end>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines);
is-deeply @accepted.sort.List, @routines.sort.List, 'every routine is accepted into TRIR'
    or diag $on-err;

# A `str` slot operand takes the operand-direct `FindCClassLocal` (#8673).
my $finds = +$on-err.lines.grep(/ 'FindCClassS' | 'FindCClassLocal' /);
my $tests = +$on-err.lines.grep(/ 'IsCClassS' /);
ok $finds == 3 && $tests == 2, 'the class ops take their typed forms'
    or diag "FindCClassS/FindCClassLocal: $finds, IsCClassS: $tests\n$on-err";
