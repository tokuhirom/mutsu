# TRIR's operand-direct string ops (#8673): `nqp::eqat` / `nqp::index` with a
# literal needle, `nqp::substr` and `nqp::findcclass` / `nqp::findnotcclass`
# over a plain `str` slot read the slot and the needle in place
# (`EqAtLocalC`, `IndexLocalC`, `SubstrLocal`, `FindCClassLocal`) instead of
# cloning them onto the boxed bank.
#
# The fixture covers hits, misses and positions past the end, non-ASCII
# strings (grapheme positions), clamped substrings, both cclass directions,
# an int operand that rebinds the string (the direct form must not be used
# there), and a callee inlined into its caller (its needle constants are
# renumbered into the caller's table).
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo
# 2026.11), and the direct forms are what the routines run.

use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-local-str-ops.raku').Str;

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
is $on-out, $off-out, 'TRIR and the untyped path agree';

# The fixture runs its calls twice.
is $on-out, q:to/END/ x 2, 'the transcript';
    eqat => 10 01 00 10
    index => 2 5 -1 1 -1
    substr => ("Mod", "bc", "b", "éll", "")
    cclass => 3 3 3 2 3
    rebinds => 0xb
    inlined => 13 0-1
    END

my @routines = <eq-at find-q cut word-end digit-at starts-q use-starts-q>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @routines);
is-deeply @accepted.sort.List, @routines.sort.List, 'every routine is accepted into TRIR'
    or diag $on-err;

my %count = <EqAtLocalC IndexLocalC SubstrLocal FindCClassLocal>.map(-> $op { $op => +$on-err.lines.grep(*.contains($op)) });
# eq-at 2 + starts-q 1 + its inlined copy 1; find-q 1 + starts-q 1 + copy 1.
ok %count<EqAtLocalC> == 4 && %count<IndexLocalC> == 3 && %count<SubstrLocal> == 1
    && %count<FindCClassLocal> == 2, 'the routines run the direct forms'
    or diag %count.raku ~ "\n$on-err";
