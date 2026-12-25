# A `for` over an array whose body pushes, stores into an array or calls a sub
# runs in its loop kernel unless the changed array is the one it runs over
# (#24032). The shapes live in t/fixtures/kernel-list-array-writes.raku.
use Test;

my $fixture = $?FILE.IO.parent(2).add('fixtures/kernel-list-array-writes.raku').Str;

sub transcript(@args, %extra-env = {}) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, |@args, :out, :err, :%env);
    ($proc.out.slurp(:close), $proc.err.slurp(:close), $proc.exitcode)
}

# What rakudo prints.
my $expected = q:to/END/;
    push 3000 2999
    rare push 4498500 at 5 at 1005 at 2005
    store 2 5998 8997000
    own push 71900 1825 1825
    own store 644 7
    alias push 1918 149
    alias store 349
    late alias 499899 1399 1399
    words w0400 w1400 w2400 w3400 w4400 2000
    own words last1 w0400 w1400 w2400 w3400 w4400
    sub 8997000
    growing sub 519400 1200
    rare sub 4498500
    last 1234
    END

my ($on, $err, $code) = transcript([$fixture]);
is $code, 0, 'the fixture runs clean with kernels on' or diag $err;
is $on, $expected, 'every shape answers what rakudo does with kernels on';
is transcript([$fixture], { MUTSU_KERNEL => 'off' })[0], $expected, 'and with kernels off';
is transcript([$fixture], { MUTSU_JIT => 'off' })[0], $expected, 'and in the interpreter';
# Once a thread has run, the loop reads a copy of the array.
my $threaded = 'await start { 1 }; ' ~ $fixture.IO.slurp;
is transcript(['-e', $threaded])[0], $expected, 'and in a program that has run a thread';

sub entries($code) {
    my $line = transcript(['-e', $code], { MUTSU_VM_STATS => '1' })[1].lines.first(*.contains('loop-kernel:')) // '';
    $line ~~ / 'entries=' (\d+) / ?? +$0 !! -1
}
my $decls = 'sub twice($n) { $n * 2 }; my @a = ^30_000; my $s = 0; my @r; my @d = 0 xx 30_000; ';
for 'for @a -> $x { @r.push($x) }',
    'for @a -> $x { $s += $x; if $x % 7000 == 6999 { @r.push("at $x") } }',
    'for @a -> $x { @d[$x] = $x * 2 }',
    'for @a -> $x { $s += twice($x) }' -> $loop {
    cmp-ok entries($decls ~ $loop), '>', 0, "enters its kernel: $loop";
}
is entries($decls ~ 'for @a -> $x { @a.push($x) if $x > 29_990 && @a < 30_100 }'), 0,
    'a loop that pushes to its own array does not';

done-testing;
