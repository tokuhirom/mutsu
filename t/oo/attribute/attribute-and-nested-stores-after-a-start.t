use v6;
use Test;

# Stores into attribute aggregates and nested elements, whole-array
# assignments and `for @a` loops take their fast paths in a program that has
# run a thread (ADR-23783 D3). Each reaches the same container as before, and
# threads that share one lose no update made under a lock.

plan 25;

await start { 1 };

class C {
    has @.a;
    has %.h;
    has Int @.t;
    has @.rows;
    method fill($n)   { for ^$n { @!a[$_] = $_ }; self }
    method keys($n)   { for ^$n { %!h{$_ % 10} = $_ }; self }
    method count($n)  { for ^$n { %!h<n>++ }; self }
    method sum()      { my $s = 0; for @!a { $s += $_ }; $s }
    method add($x)    { @!a.push($x); self }
    method reset(*@v) { @!a = @v; self }
    method typed($v)  { @!t[0] = $v; self }
    method cell($i, $j, $v) { @!rows[$i][$j] = $v; self }
    method at($i)     { @!a[$i] }
    method bind($v is rw) { @!a[0] := $v; self }
}

my $x = C.new;
my $y = C.new;
$x.fill(50);
$y.fill(3);
is $x.a.elems, 50, 'element stores into @!a';
is $y.a, [0, 1, 2], "another object's array is its own";
is $x.sum, 1225, 'for @!a reads them';
$x.keys(100);
is $x.h.elems, 10, 'element stores into %!h';
is $x.h<3>, 93, 'the last store of a key stands';
is $y.h.elems, 0, "another object's hash is its own";
$x.count(40);
is $x.h<n>, 40, '%!h<n>++ counts';
my $held = $y.a;
$y.reset(7, 8);
is $held, [7, 8], '@!a = ... refills the array others hold';
$y.add(9);
is $held, [7, 8, 9], '@!a.push reaches it';
my $bound = 5;
$y.bind($bound);
$bound = 6;
is $y.at(0), 6, 'a bound element is read through';
$y.fill(1);
is $bound, 0, 'and stored through';
is $x.typed(4).t, [4], 'a typed attribute takes its type';
throws-like { $x.typed('no') }, X::TypeCheck, 'and refuses another';

my @m = [1, 2], [3, 4];
my $row = @m[1];
@m[$_ % 2][1] = $_ for ^10;
is @m, [[1, 8], [3, 9]], '@m[$i][$j] = $v';
is $row, [3, 9], 'the row is the same array';
my %deep = a => { b => 1 };
%deep<a>{$_} = $_ for ^3;
is %deep<a>.elems, 4, '%h<k>{$i} = $v';
is C.new(rows => [[1, 2], [3, 4]]).cell(1, 0, 'z').rows, [[1, 2], ['z', 4]],
    'a row of an attribute';

my @src = 1, 2, 3;
my @dst;
@dst = @src for ^3;
@src[0] = 10;
is @dst, [1, 2, 3], '@dst = @src copies';
@dst = @dst;
is @dst, [1, 2, 3], '@dst = @dst keeps the contents';

my @seen;
my @grow = 1, 2, 3;
for @grow { @seen.push($_); @grow.push(4) if $_ == 3 }
is @seen, [1, 2, 3, 4], 'for @a sees what its body pushes';
my @long = ^500;
my $total = 0;
for ^20 { for @long { $total += $_ } }
is $total, 2495000, 'a hot for @a loop';

# Threads on one object.
my $shared = C.new(a => 0 xx 400);
await (^4).map: -> $t { start { for ^100 { $shared.a[$t * 100 + $_] = 1 } } };
is $shared.sum, 400, 'stores of disjoint elements all land';
my $lock = Lock.new;
await (^4).map: -> $t { start { for ^100 { $lock.protect: { $shared.count(1) } } } };
is $shared.h<n>, 400, '++ under a lock loses nothing';

# Unsynchronized refills and stores: any order is right, none may crash.
my $race = C.new(a => 0 xx 8, rows => [[0 xx 8], [0 xx 8]]);
await (^4).map: -> $t { start {
    for ^300 {
        $race.reset($t xx 8) if $_ %% 3;
        $race.fill(8);
        $race.cell($t % 2, $_ % 8, $t);
        $race.sum;
    }
} };
is $race.a.elems, 8, 'racing refills leave a whole array';
is $race.rows.map(*.elems), (8, 8), 'and whole rows';
