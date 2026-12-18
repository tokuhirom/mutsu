# Loop kernels compare `Str` lanes with `lt` / `gt` / `le` / `ge` as well as
# `eq` / `ne` (ADR-22513 D2): the fused `StrCmpLocals` op of any of the six
# comparisons is one leaf helper call ordering the two strings as the
# built-in operators do (`str_prim::str_order`). The fixture must print the
# same with kernels on and off (and as rakudo), and its loops must run as
# kernels.
use Test;

plan 4;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-str-order-cmp.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on, $on-err) = transcript({ MUTSU_VM_STATS => '1' });
my ($off, $) = transcript({ MUTSU_KERNEL => 'off' });

is $on, "eq-lt 4000\norder 4000 0 4000 4000\nnon-ascii 8000\n", 'the comparisons answer as rakudo';
is $off, $on, 'kernels on and off agree';
my $line = $on-err.lines.first(*.contains('loop-kernel:')) // '';
ok $line ~~ / 'compiles=' (\d+) / && $0 >= 3, 'each loop compiles a kernel' or diag $line;
ok $line ~~ / 'entries=' (\d+) / && $0 >= 3, 'and enters it' or diag $line;
