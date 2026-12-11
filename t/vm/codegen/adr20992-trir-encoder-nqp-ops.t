# ADR-20992 Part A: the typed TRIR forms of the `nqp::` ops a type-dispatching
# encoder runs per value -- `nqp::istype` against a type, `nqp::isconcrete`,
# `nqp::decont`, `nqp::atpos` with a native index and `nqp::push_s` -- run
# without the by-id generic dispatch, and hand every operand they do not
# serve themselves (a user-class instance, a subset type, a non-constant
# type, a boxed index, a high-level List, a raw `list_s`, a non-string value)
# on to the generic op.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo),
# every routine is accepted, the typed forms are what the chunks contain, and
# every call runs in TRIR to completion, so the agreement is not vacuous.
use Test;

plan 7;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-encoder-nqp-ops.raku').Str;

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
    encode => 1,"a",true,null,other,false,-7,"",
    encode-array => 3,"b",null,
    types => 1 1 0 0 1 1 0 1 1 1 0 0 1 1 1
    dynamic-type => 1 0
    concrete => 1 0 1 0 1 1 0 4 0
    positions => c a b 0
    refused-atpos => This type (List) does not support positional operations
    pushes => 2 x a,b,42
    push-other => died
    END

my @routines = <encode-all types dynamic-type concrete positions refused-atpos pushes push-other>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines);
is-deeply @accepted.sort.List, @routines.sort.List, 'every shape routine is accepted into TRIR'
    or diag $on-err;

my @typed = $on-err.lines.map({ m/^ \s+ \d+ \s+ (IsTypeO|IsConcreteO|DecontO|AtPosO|PushSO) >> / ?? ~$0 !! Empty });
is-deeply @typed.unique.sort.List, <AtPosO DecontO IsConcreteO IsTypeO PushSO>.List,
    'the chunks carry every typed form';

# Sixteen calls (eight routines, twice each), none of them declined at the
# binder or bailed: every answer above came out of a TRIR body.
my ($, $, $stats-err) = transcript({ MUTSU_VM_STATS => '1' });
my $stats = $stats-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok %n<completed> == 16 && %n<bails> == 0 && %n<bind-declines> == 0,
    'every call ran in TRIR to completion'
    or diag "trir stats line was: '$stats'";
