# A loop kernel reads an attribute of an object the loop never changes once
# per poll, not once per iteration (`vm_loop_kernel_obj_memo`). Its answers
# must be those of the general path, also when the loop, or another thread,
# does change what the attribute holds. The expected lines are rakudo's.
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-kept-attr-reads.raku').Str;

sub transcript(*%extra) {
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :env(|%*ENV, |%extra));
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($out, $err)
}

my ($out, $err) = transcript(MUTSU_VM_STATS => '1');
is-deeply $out.lines.List, <
    zero=27945259 moved=27920681 two=25065000 num=18756250 cond=2176
    overflow=9223372036854778999 element=12497500 store=12497500 thread=True
>.map(*.Str).List, 'the loops answer as rakudo';
is transcript(MUTSU_KERNEL => 'off')[0], $out, 'the same without kernels';
is transcript(MUTSU_JIT => 'off')[0], $out, 'the same without the JIT';

# Not vacuous: the loops ran as kernels.
my $stats = $err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'entries=' (\d+) / && $0 >= 5, "the loops ran as kernels ($stats)";
