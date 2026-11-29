use Test;

# A counted loop in a closure that reads a captured variable runs as a loop
# kernel, reading the captured cell on every iteration (#18274). Every shape
# the kernel does not serve must still answer what the interpreter answers.

plan 12;

sub run-reads(int $n) {
    my @data = ^256;
    my @alias := @data;
    my $seed = 7;
    my $sref := $seed;
    my $blk = {
        my $s = 0;
        for ^$n -> $i { $s += @alias[$i +& 255] + $sref }
        $s
    };
    $blk()
}
is run-reads(1000), 124716 + 7000, 'captured array element and scalar reads';
is run-reads(3), 3 + 21, 'a short loop';

sub captured-scalar(int $n, $v) {
    my $x = $v;
    my $blk = { my $s = 0; for ^$n -> $i { $s += $x }; $s };
    $blk()
}
is captured-scalar(100, 3), 300, 'an Int capture';
is captured-scalar(100, 1.5), 150, 'a Rat capture takes the generic path';
is captured-scalar(100, 2e0), 200e0, 'a Num capture takes the generic path';

sub changes-between-runs() {
    my @a = 1 xx 4;
    my $blk = { my $s = 0; for ^100 -> $i { $s += @a[$i +& 3] }; $s };
    my $first = $blk();
    @a[2] = 101;
    "$first,{$blk()}"
}
is changes-between-runs(), '100,2600', 'a later write to the captured array is seen';

sub mixed-elements() {
    my @a = 1, 2, 'x', 4;
    my $blk = { my $s = 0; for ^40 -> $i { $s += @a[$i +& 1] }; $s };
    my $ok = $blk();
    my @b = 1, Int, 3, 4;
    my $blk2 = { my $s = 0; for ^40 -> $i { $s += (@b[$i +& 3] // 0) }; $s };
    "$ok,{$blk2()}"
}
is mixed-elements(), '60,80', 'non-Int and undefined elements take the generic path';

sub holes() {
    my @a;
    @a[3] = 5;
    my $blk = { my $s = 0; for ^20 -> $i { $s += (@a[$i +& 3] // 1) }; $s };
    $blk()
}
is holes(), 5 * 5 + 15, 'holes in the captured array';

sub in-threads() {
    my @data = ^64;
    my @alias := @data;
    my $k = 2;
    my $kref := $k;
    my @p = (^3).map: -> $t {
        start { my $s = 0; for ^640 -> $i { $s += @alias[$i +& 63] * $kref }; $s }
    };
    (await @p).join(',')
}
is in-threads(), '40320,40320,40320', 'captured reads in start blocks';

sub sees-other-thread() {
    my $flag = 0;
    my $fref := $flag;
    my $writer = start { sleep 0.05; $fref = 1 };
    my $reader = start {
        my $seen = 0;
        my $deadline = now + 10;
        while now < $deadline {
            my $s = 0;
            for ^1000 -> $i { $s += $fref }
            if $s > 0 { $seen = 1; last }
        }
        $seen
    };
    await $writer;
    await $reader
}
is sees-other-thread(), 1, 'a write from another thread is seen by later reads';

{
    my @g = ^10;
    my $blk = { my $s = 0; for ^10 -> $i { $s += @g[$i] }; $s };
    is $blk(), 45, 'a captured array read before a user subscript exists';
}

{
    my @log;
    my $mod = 3;
    my $blk = { my $s = 0; for ^30 -> $i { $s += $i % $mod }; $s };
    is $blk(), 30, 'a captured modulus';
}
