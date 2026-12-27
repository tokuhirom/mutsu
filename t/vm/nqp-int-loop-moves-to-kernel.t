# A routine whose loops are plain `nqp::` integer loops starts in TRIR and moves
# to a loop kernel once it has iterated enough (ADR-9291). Its answers must not
# change on the way: the fixture, whose shapes live in
# t/fixtures/nqp-int-loop-shapes.raku, runs with the move, without TRIR and
# without the JIT. The expected lines are rakudo's.
use Test;

plan 6;

my $fixture = $?FILE.IO.parent(2).add('fixtures/nqp-int-loop-shapes.raku').Str;

sub transcript(*%extra) {
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :env(|%*ENV, |%extra));
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($code, $out, $err) = transcript(MUTSU_VM_STATS => '1');
is $code, 0, 'the fixture runs clean' or diag $err;

my @expected = (10000, 15000 ... 35000).map: {
    "2500 -6102805600743884877 1030 5997000 1667 -1 $_ Int 6002"
};
is-deeply $out.lines, (|@expected, '1 7 402 0 -1').List,
    'every loop answers as rakudo before, at and after the move';

is transcript(MUTSU_TRIR => 'off')[1], $out, 'the same without TRIR';
is transcript(MUTSU_JIT => 'off')[1], $out, 'the same without the JIT';

# Not vacuous: the loops did run as kernels, and also in TRIR.
my $stats = $err.lines.first(*.contains('loop-kernel:')) // '';
ok $stats ~~ / 'entries=' (\d+) / && $0 >= 30, "the loops ran as kernels ($stats)";
my $trir = $err.lines.first(*.contains('trir:')) // '';
ok $trir ~~ / 'completed=' (\d+) / && $0 > 0, "and began in TRIR ($trir)";
