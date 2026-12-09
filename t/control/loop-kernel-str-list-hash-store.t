# `%h{$_} = $v` over a list of plain Strs -- a materialized list or an Array
# iterated in place -- runs as a `Str` list loop kernel that stores keyed by
# the item (vm_kernel_hash_item, #7549). It must leave exactly what the
# generic loop leaves, including a bail that reruns an iteration generically
# and the shapes the kernel must refuse.
#
# The fixture runs three ways: kernels on, `MUTSU_KERNEL=off` and
# `MUTSU_JIT=off`. The shapes live in t/fixtures/kernel-str-list-store-shapes.raku.
use Test;

plan 8;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-str-list-store-shapes.raku').Str;
ok $fixture.IO.e, "fixture is where this test expects it ($fixture)";

sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off-code, $off-out) = transcript({ MUTSU_KERNEL => 'off' });
my ($nojit-code, $nojit-out) = transcript({ MUTSU_JIT => 'off' });

is $on-code, 0, 'the fixture runs clean with kernels on' or diag $on-err;
is $off-code, 0, 'the fixture runs clean with kernels off';
is $nojit-code, 0, 'the fixture runs clean with the JIT off';
is $on-out, $off-out, 'kernels on and off agree on every shape';
is $on-out, $nojit-out, 'kernels and the interpreter agree on every shape';

# Not vacuous: list kernels were compiled and entered, and one bailed.
my $stats = $on-err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'compiles=' (\d+) .* 'entries=' (\d+) .* 'bails=' (\d+) / && $0 > 0 && $1 > 0 && $2 > 0,
    "list kernels were compiled, entered and bailed ($stats)";

my %got = $on-out.lines.map({ .split('=', 2) }).map({ .[0] => .[1] });
is-deeply
    %got<topic-int param-num overwrite bound carried typed-default mixed outer live-push live-read>.List,
    ('40,1,1,40', '40,0.5,Num', '41,2,9', '5,5,5,40', '0,117,120', '160,6,-1', '41,1',
     'outer,40', '30,21,1', '40,40,key39').List,
    'the transcript carries the expected answers';
