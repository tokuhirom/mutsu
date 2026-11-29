# ADR-0110 §3.1 / #19665: a TRIR routine loads a free variable on its first
# read, not when the call starts.
#
# A seed that finds the binding cache current leaves each free-variable slot
# empty; the first read loads the binding as it is then, and a reseed after a
# call leaves an empty slot empty. The fixture covers a variable read only on
# a rare branch (JSON::Fast's `str-escape` shape), one read first after a call
# that rebinds it, one read before and after such a call, an inlined callee's
# variable on a rare branch, one rebound from the mainline between calls
# that never read it, and one rebound by a call that re-enters the routine
# (which re-resolves the cached bindings) before the outer call's first read.
# The transcript must be the same with TRIR on, with inlining off and with
# TRIR off, and is pinned against rakudo 2026.11.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(3).add('fixtures/trir-outer-first-read.raku').Str;

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($no-code, $no-out, $no-err) = transcript({ MUTSU_TRIR_INLINE => '0' });
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean'
    or diag "stderr was:\n$on-err";
is $no-out, $on-out, 'inlining off agrees';
is $off-out, $on-out, 'TRIR off agrees';

is $on-out, q:to/END/, 'the transcript';
    plain=plain0,plain19
    quote=a\"b
    rebound=''x''
    plain-again=y
    late=1,5,5
    both=33,38,88
    pick=66,71,67,71
    pick-rebound=701,2
    maybe=-1,-1,-1,-1,-1|22
    recursive=2,2
    END

# Not vacuous: the routines ran on TRIR.
my $line = $on-err.lines.first(*.contains('trir: entries=')) // '';
ok +(($line ~~ / 'entries=' (\d+) /)[0] // 0) > 0, 'TRIR routines were entered';
