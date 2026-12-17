# Loop kernels inline methods that construct an object, and calls on the
# object such a method returns (ADR-22539): `$acc += $p.shift(1).len2` with
# `method shift($d) { Point.new(...) }` runs with no allocation and no call.
# Every shape must leave exactly what the interpreter leaves; the shapes
# outside the closed lists (an escaping temporary, a `TWEAK`, a `DESTROY`
# anywhere) must decline.
#
# The shapes fixture runs three ways: kernels on, `MUTSU_KERNEL=off` and
# `MUTSU_JIT=off`. The shapes live in t/fixtures/kernel-obj-call-shapes.raku.
use Test;

plan 10;

my $dir = $?FILE.IO.parent(3).add('fixtures');
my $fixture = $dir.add('kernel-obj-call-shapes.raku').Str;
my $destroy = $dir.add('kernel-obj-call-destroy.raku').Str;
ok $fixture.IO.e && $destroy.IO.e, "fixtures are where this test expects them ($dir)";

sub transcript($file, %extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $file, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript($fixture, { MUTSU_VM_STATS => '1' });
my ($off-code, $off-out) = transcript($fixture, { MUTSU_KERNEL => 'off' });
my ($nojit-code, $nojit-out) = transcript($fixture, { MUTSU_JIT => 'off' });

is $on-code, 0, 'the fixture runs clean with kernels on' or diag $on-err;
is $off-code, 0, 'the fixture runs clean with kernels off';
is $nojit-code, 0, 'the fixture runs clean with the JIT off';
is $on-out, $off-out, 'kernels on and off agree on every shape';
is $on-out, $nojit-out, 'kernels and the interpreter agree on every shape';

# Not vacuous: kernels were compiled and entered, and one bailed.
my $stats = $on-err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'compiles=' (\d+) .* 'entries=' (\d+) .* 'bails=' (\d+) / && $0 > 0 && $1 > 0 && $2 > 0,
    "loop kernels were compiled, entered and bailed ($stats)";

# The answers rakudo gives.
my %got = $on-out.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is-deeply
    %got<objects chain args num overflow escape tweak>.List,
    ('15144402', '329991', '39997', '8012000', '3215997', '19994,2,3,4,5', '16000,8000').List,
    'the transcript carries the expected answers';

# A `DESTROY` anywhere: the same loop runs, and no kernel replaces it.
my ($d-code, $d-out, $d-err) = transcript($destroy, { MUTSU_VM_STATS => '1' });
is $d-out, "destroy=15144402\n", 'the loop gives its answer with a DESTROY declared';
my $d-stats = $d-err.lines.first(*.contains('loop-kernel:')) // '';
ok $d-stats ~~ / 'compiles=0 ' /, "no loop kernel with a DESTROY declared ($d-stats)";
