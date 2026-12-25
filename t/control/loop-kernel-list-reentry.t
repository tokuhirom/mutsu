# A `for` over a list goes back into its loop kernel after a bail (#23969). The
# shapes live in t/fixtures/kernel-list-reentry.raku; each is run three ways.
use Test;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-list-reentry.raku').Str;

sub transcript(@args, %extra-env = {}) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, |@args, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close), $proc.exitcode)
}

# What rakudo prints.
my $expected = q:to/END/;
    named 12497500 at 5 at 1005 at 2005 at 3005 at 4005
    topic 9003000 500 1000 1500 2000 2500 3000 3500 4000 4500 5000 5500 6000
    slot topic 12497500 7
    every 1 12497500 5000
    every 2 12497500 2500
    every 3 12497500 1667
    every 16 12497500 313
    every 17 12497500 295
    every 18 12497500 278
    every 63 12497500 80
    every 64 12497500 79
    every 65 12497500 77
    store 8093806
    splice 8093806
    grow 4084200 2401
    shrink 1124250 1500
    assign 1999000 2000 1 2 3
    type 1997302.5 2000
    last 4000000
    words 14 k0429 k1429 k2429 k3429 k4428 k5428 k6428
    die 7998000 outer stop
    closures 12497500 1,1501,3001,4501
    gather 24995000 0 1234 2468 3702 4936
    END

my ($on, $err, $code) = transcript([$fixture]);
is $code, 0, 'the fixture runs clean with kernels on' or diag $err;
is $on, $expected, 'every shape answers what rakudo does with kernels on';
is transcript([$fixture], { MUTSU_KERNEL => 'off' })[0], $expected, 'and with kernels off';
is transcript([$fixture], { MUTSU_JIT => 'off' })[0], $expected, 'and in the interpreter';

# One bail for each time the branch is taken: the loop went back in between.
sub bails($code) {
    my $line = transcript(['-e', $code], { MUTSU_VM_STATS => '1' })[1].lines.first(*.contains('loop-kernel:')) // '';
    $line ~~ / 'bails=' (\d+) / ?? +$0 !! -1
}
my @cases =
    ('an array',  'my @a = ^30_000; for @a -> $x { $s += $x; if $x % 7000 == 6999 { $n = $n + "1".Int } }'),
    ('the topic', 'my @a = ^30_000; for @a { $s += $_; if $_ % 7000 == 6999 { $n = $n + "1" } }'),
    ('a list',    'my $l = (^30_000).List; for $l.list -> $x { $s += $x; if $x % 7000 == 6999 { $n = $n + "1".Int } }');
for @cases -> ($name, $loop) {
    is bails('my $s = 0; my $n = 0; ' ~ $loop), 4, "the loop over $name goes back in after each bail";
}

done-testing;
