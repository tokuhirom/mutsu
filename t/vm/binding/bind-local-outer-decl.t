# ADR-9291 D11: `$t := $w` of a variable the routine does not own compiles
# to `BindLocalScalar { lex_free: true }`, and a loop kernel runs it and a
# body's `my $x := $u` once per run. Every shape must print what the general
# bind prints: the alias both ways, a typed and a readonly outer variable,
# a closure made before the loop, a loop with no iteration, and for the
# declaration an unused alias, a write through it, closures made in the
# loop and a native source.
#
# The fixture runs three ways: as is, `MUTSU_BIND_LOCAL_SLOT=off` and
# `MUTSU_KERNEL=off`. The shapes live in t/fixtures/bind-local-outer-decl-shapes.raku.
use Test;

plan 7;

my $fixture = $?FILE.IO.parent(3).add('fixtures/bind-local-outer-decl-shapes.raku').Str;
ok $fixture.IO.e, "fixture is where this test expects it ($fixture)";

sub transcript(%extra-env, *@flags) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, |@flags, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off-code, $off-out) = transcript({ MUTSU_BIND_LOCAL_SLOT => 'off' });
my ($kernel-code, $kernel-out) = transcript({ MUTSU_KERNEL => 'off' });

is $on-code, 0, 'the fixture runs clean' or diag $on-err;
is $off-code + $kernel-code, 0, 'the fixture runs clean with each switch off';
is $on-out, $off-out, 'the fused bind agrees with the general bind';
is $on-out, $kernel-out, 'loop kernels agree with the interpreter';

is $on-out.lines.join("\n"), q:to/END/.chomp, 'the expected answers';
    outer 11 11
    outer 301
    outer 5 died
    outer 7 died
    outer 42
    outer kept
    outer 300 3
    outer 300
    outer 11,11,11
    outer 300 4
    END

# Not vacuous: the outer binds fused, and loops ran in kernels.
my $dump = transcript({}, '--dump-bytecode')[1];
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
my $entries = $line ~~ / 'entries=' (\d+) / ?? +$0 !! 0;
ok $dump.contains('lex_free: true') && $entries >= 4,
    "the outer binds compile to the lex_free bind and the loops ran in kernels ($line)";
