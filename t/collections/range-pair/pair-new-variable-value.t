# `Pair.new($key, $value)` with variables, in every place a variable can live.
# The pair's value is the variable's container; its key is not.
use Test;

plan 28;

my $w = 1;
my $s = "ab";
my &captured = { Pair.new($s, $w) };
for 1..3 -> $time {
    my $p = captured();
    $w = 10 + $time;
    is $p.value, 10 + $time, "a captured variable is shared ($time)";
    $p.value = 20 + $time;
    is $w, 20 + $time, "in both directions ($time)";
    $s = "key$time";
    isnt $p.key, $s, "the key is not ($time)";
}

sub from-params($a, $b) { Pair.new($a, $b) }
is-deeply (from-params("k", 2), from-params(3, 4.5), from-params(1e0, "v")), ("k" => 2, 3 => 4.5, 1e0 => "v"), 'parameters';
my $caller = 7;
my $of-param = from-params("k", $caller);
$caller = 8;
is $of-param.value, 7, "a parameter is not the caller's variable";
dies-ok { $of-param.value = 9 }, 'and cannot be written';

sub locals() {
    my $a = 0;
    my @pairs = (^3).map: { Pair.new($_, $a) };
    $a = 5;
    @pairs.map(*.value).join(',')
}
is locals(), '5,5,5', 'one local, three pairs';

my @made;
for 1..3 -> $k { my $v = $k * 2; @made.push(Pair.new(($k, $v).join(':'), $v)) }
is-deeply @made, [("1:2") => 2, ("2:4") => 4, ("3:6") => 6], 'each turn of a loop has its own variable';
@made[0].value = 'x';
is @made.map(*.value).join(','), 'x,4,6', 'written one at a time';

my Int $typed = 3;
my $tp = Pair.new("k", $typed);
$tp.value = 8;
is $typed, 8, 'a typed variable is shared';
my $unset;
my $up = Pair.new("k", $unset);
$up.value = 1;
is $unset, 1, 'and so is one that has no value yet';

my @array = 1, 2;
my $ap = Pair.new("k", @array);
@array.push(3);
is $ap.value.elems, 3, 'an array is kept';
my $held = [1, 2];
my $hp = Pair.new("k", $held);
$held = [4];
is-deeply $hp.value, [4], 'an array in a scalar follows the scalar';
my %hash = a => 1;
my $hash-pair = Pair.new("k", %hash);
%hash<b> = 2;
is $hash-pair.value.elems, 2, 'a hash is kept';

given 5 { is-deeply Pair.new("k", $_), "k" => 5, 'the topic' }
my @t = 1, 2;
Pair.new("k", $_).value++ for @t;
is-deeply @t, [2, 3], 'the topic of a loop is the element';

constant C = 5;
is-deeply Pair.new(C, C), 5 => 5, 'a constant';

my @args = "k", 1;
is-deeply Pair.new(|@args), "k" => 1, 'a slip gives both';
my $one = "k";
dies-ok { Pair.new($one) }, 'one argument is not enough';
dies-ok { Pair.new($one, $w, $w) }, 'and three are too many';

class Pear { has $.a; method new($x, $y) { self.bless(a => "$x$y") } }
is Pear.new($one, $w).a, "k$w", "another class's constructor";
{
    my class Pair { has $.a; method new($x, $y) { self.bless(a => "$x-$y") } }
    is Pair.new($one, $w).a, "k-$w", 'a class that is named Pair';
}
