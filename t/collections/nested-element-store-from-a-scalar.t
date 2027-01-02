use Test;

# `$m[$i][$j] = v`, and `@a[$i][$j] = v` on a variable that a closure took
# along, store into the row directly when every container on the way is plain.
plan 36;

sub fill($n) {
    my $m = [[0 xx 3] xx 3];
    for ^$n -> $i { for ^3 -> $j { $m[$i % 3][$j] = $i * 10 + $j } }
    $m
}
is-deeply fill(300), [[2970, 2971, 2972], [2980, 2981, 2982], [2990, 2991, 2992]], 'a matrix in a scalar';

my $m = [[1, 2], [3, 4]];
my $row = $m[1];
my $same = $m;
is ($m[1][0] = 9), 9, 'the store answers the value';
is-deeply $row, [9, 4], 'a held row sees it';
is-deeply $same, [[1, 2], [9, 4]], 'another variable with the container sees it';
$m[1][3] = 7;
is $m[1].elems, 4, 'a store behind the end grows the row';
$m[2][1] = 5;
is $m.elems, 3, 'a missing row is made';
$m[0][0] = (1, 2);
is-deeply $m[0][0], $(1, 2), 'a list is one element';
$m[0][1] = Nil;
is-deeply $m[0][1], Any, 'Nil empties the element';

my @a = [1, 2], [3, 4];
my &store = -> $i, $j, $v { @a[$i][$j] = $v };
store(1, 1, $_) for ^300;
is-deeply @a, [[1, 2], [3, 299]], 'an array that a closure took along';
my $s = [[1, 2], [3, 4]];
my &store-s = -> $i, $j, $v { $s[$i][$j] = $v };
store-s(0, 1, $_) for ^300;
is-deeply $s, [[1, 299], [3, 4]], 'a scalar that a closure took along';

my $h = { a => { b => 1 }, l => [1, 2] };
$h<a><b> = 2; $h<a><c> = 3; $h<l>[0] = 4;
is-deeply $h, { a => { b => 2, c => 3 }, l => [4, 2] }, 'hashes and arrays';
$m[0][0] = 1;
$m[0][0] += 5;
is $m[0][0], 6, '+=';

my $list = ((1, 2), (3, 4));
dies-ok { $list[0][1] = 3 }, 'an element of a List cannot be assigned';
my $half = ([1, 2], [3, 4]);
$half[0][1] = 3;
is $half[0][1], 3, 'an Array in a List can';

my Int @t = 1, 2;
my $typed = [@t,];
dies-ok { $typed[0][1] = "x" }, 'the type of the row is checked';
is-deeply $typed[0][1], 2, '... and nothing is stored';
my int @nat = 1, 2;
my $native = [@nat,];
$native[0][1] = 7;
is $native[0][1], 7, 'a native row';

my $x = 5;
my $b = [[1, 2], [3, 4]];
$b[1][1] := $x;
$b[1][1] = 6;
is $x, 6, 'a bound element is stored through';

my @def is default(9) = [1, 2], [3, 4];
@def[1][1] = Nil;
is-deeply @def[1][1], Any, 'the default of the outer array is not that of the row';

{
    my $m = [[0, 0],];
    sub inner { $m[0][1] = 4 }
    { my $m = [[5, 5],]; my &f = { $m[0][1] = 6 }; f(); is $m[0][1], 6, 'the variable of an inner block' }
    inner();
    is $m[0][1], 4, '... and the one outside it';
}

class Grid {
    has $!g = [[0, 0], [0, 0]];
    method put($i, $j, $v) { $!g[$i][$j] = $v; self }
    method g { $!g }
}
my $g = Grid.new;
$g.put(1, 0, $_) for ^300;
is-deeply $g.g, [[0, 0], [299, 0]], 'a private attribute';
is-deeply Grid.new.g, [[0, 0], [0, 0]], 'another object keeps its own';

my $big = [[0 xx 50] xx 4];
await (^4).map: -> $t { start { $big[$t][$_] = $t * 100 + $_ for ^50 } };
is $big.map(*.sum).join(","), "1225,6225,11225,16225", 'stores from several threads';

# Attributes, with every step a position or a key.
class Rows {
    has $.m is rw = [[1, 2], [3, 4]];
    has @.a = [1, 2], [3, 4];
    has %.h = a => { b => 1 }, l => [1, 2];
    has $.u;
    has $.z is rw;
    method put($i, $j, $v)   { $!m[$i][$j] = $v; @!a[$i][$j] = $v; self }
    method key($k, $l, $v)   { %!h{$k}{$l} = $v }
    method in-list($i, $v)   { %!h<l>[$i] = $v }
    method add($v)           { $!m[0][0] += $v; $!m[0][0] }
    method fresh($v)         { $!m = [[0, 0], [0, 0]]; $!m[1][1] = $v; $!m }
    method twice($v)         { self.put(0, 1, $v); self.put(0, 1, $v + 1); $!m[0][1] }
    method make($v)          { $!u[1][0] = $v; $!u }
    method own($v)           { my $q = $!m; $q[1][0] = $v; $!m[1][0] }
    method pending($v)       { $!z = $v; $!m[0][0] = $!z; $!z = 0; $!m[0][0] }
}
class Sub is Rows { has $.extra = 1 }
for Rows, Sub -> \T {
    my $o = T.new;
    my $held = $o.m;
    $o.put(1, 0, $_) for ^300;
    $o.key("a", "b", $_), $o.key("a", "c", 7), $o.in-list(1, $_) for ^300;
    is-deeply $o.m, [[1, 2], [299, 4]], "{T.^name}: a scalar attribute";
    is-deeply $held, $o.m, '... keeps its container';
    is-deeply $o.a, [[1, 2], [299, 4]], '... an array attribute';
    is-deeply $o.h, { a => { b => 299, c => 7 }, l => [1, 299] }, '... a hash attribute';
    my @got;
    for ^300 {
        @got = $o.add(1), $o.twice($_), $o.own($_), $o.pending($_), $o.fresh($_)[1][1], $held[1][0];
    }
    is-deeply @got, [1, 300, 299, 299, 299, 0], '... stores between other steps of a method';
    $o.make($_) for ^300;
    is-deeply $o.u, [Any, [299]], '... a missing container is made';
}
