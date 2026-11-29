use Test;

# A loop kernel reads `@a[$i]` inline through the array's element view. Every
# element it cannot read as the kernel's kind -- an index out of range or
# negative, a big Int, a Str, a Num in an Int read, an element container --
# must bail that iteration and give what the generic loop gives.

plan 10;

my @ints = ^256;
my $s = 0;
for ^50000 -> $i { $s += @ints[$i +& 255] }
is $s, 6367960, 'Int reads';

my @nums = (^256).map(* + 0.5e0);
my $n = 0e0;
for ^20000 -> $i { $n += @nums[$i +& 255] }
is $n, 2556416e0, 'Num reads';

my @short = 1, 2, 3;
my $t = 0;
for ^10 -> $i { $t += @short[$i] // 100 }
is $t, 706, 'an index past the end';

my @neg = 10, 20, 30;
my $u = 0;
for ^1000 -> $i { $u += @neg[$i - 1] // 0 if $i > 0 }
is $u, 60, 'indices past the end once the loop has warmed up';

my @big = ^256;
@big[100] = 2 ** 70;
my $b = 0;
for ^256 -> $i { $b += @big[$i] }
is $b, 2 ** 70 + 32640 - 100, 'a big Int element';

my @mixed = ^256;
@mixed[7] = '1000';
my $m = 0;
for ^256 -> $i { $m += @mixed[$i] }
is $m, 32640 - 7 + 1000, 'a Str element';

my @intnum = ^256;
@intnum[3] = 1.5e0;
my $k = 0;
for ^256 -> $i { $k += @intnum[$i] }
is $k, 32640 - 3 + 1.5, 'a Num element in an Int array';

my @celled = ^256;
my $x := @celled[5];
$x = 50;
my $c = 0;
for ^256 -> $i { $c += @celled[$i] }
is $c, 32640 - 5 + 50, 'a bound element';

my @data = ^256;
my @alias := @data;
my $sref = 7;
my $r = 0;
for ^50000 -> $i { $r += @alias[$i +& 255] + $sref }
is $r, 6717960, 'a bound array (bench-threads-serial)';

my @two = ^64;
my @three = (^64).map(* * 2);
my $w = 0;
for ^6400 -> $i { $w += @two[$i +& 63] + @three[($i + 1) +& 63] }
is $w, 604800, 'two arrays read in one loop';
