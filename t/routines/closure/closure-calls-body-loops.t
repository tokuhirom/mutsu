use Test;

plan 42;

# A closure whose body has a `for` loop, called through a variable.

my &range = -> $m { my $s = 0; for ^$m -> $i { $s = $s + $i }; $s };
is range(4), 6, 'a named loop variable over a range';
is range(0), 0, 'an empty range';
is range(100), 4950, 'a long one';

my &topic = -> @l { my $s = 0; for @l { $s = $s + $_ }; $s };
is topic([1, 2, 3]), 6, 'the topic over an array parameter';
is topic((1, 2)), 3, '... a list';
is topic(1 .. 4), 10, '... a range';
is topic((1, 2, 3).map(* + 1)), 9, '... a lazy sequence';
is topic([]), 0, '... an empty array';

$_ = 'outer';
is topic([5]), 5, 'the caller has a topic';
is $_, 'outer', '... which the loop leaves alone';

my @cap = 1, 2, 3;
my &captured = -> $k { my $s = 0; for @cap -> $e { $s = $s + $e * $k }; $s };
is captured(2), 12, 'over a captured array';
@cap.push(4);
is captured(1), 10, '... which grew';

my @seen;
my &into = -> $m { for ^$m -> $i { @seen.push($i) }; $m };
is into(3), 3, 'the body calls a method of a captured array';
is @seen.join(','), '0,1,2', '... for each item';

my %count;
my &tally = -> @w { for @w -> $w { %count{$w}++ }; 1 };
tally(<a b a>);
is %count<a>, 2, 'the body stores into a captured hash';
is %count<b>, 1, '... under each key';

my $total = 0;
my &sum = -> @l { for @l -> $e { $total = $total + $e }; $total };
is sum([1, 2]), 3, 'the body assigns a captured scalar';
is $total, 3, '... which its owner sees';

my &nested = -> $m {
    my $s = 0;
    for ^$m -> $i { for ^$i -> $j { $s = $s + $j + 1 } }
    $s
};
is nested(4), 10, 'a loop in a loop';

my &inner-my = -> $m {
    my $s = 0;
    for ^$m -> $i { my $sq = $i * $i; $s = $s + $sq }
    $s
};
is inner-my(4), 14, 'a `my` in the loop body';

my &twice = -> $m {
    my $s = 0;
    for ^$m -> $i { $s = $s + $i }
    for ^$m -> $i { $s = $s + 10 }
    $s
};
is twice(3), 33, 'two loops with one name';

my &same-name = -> $i { my $s = 0; for ^3 -> $i { $s = $s + $i }; $s * 10 + $i };
is same-name(7), 37, 'the loop variable hides a parameter';

my &dies = -> @l { my $s = 0; for @l -> $e { $s = $s + $e.foo }; $s };
throws-like { dies([1]) }, X::Method::NotFound, 'an error in the loop body';
is $_, 'outer', '... leaves the topic';
is range(3), 3, '... and later calls work';

my &readonly = -> @l { for @l -> $e { $e = 1 }; 1 };
dies-ok { readonly([1]) }, 'the loop variable is read-only';

my @src = 1, 2;
my &modify = -> @l { for @l { $_++ }; 1 };
modify(@src);
is @src.join(','), '2,3', 'the topic modifies the elements';

my &rec = -> $d { my $s = 0; for ^$d -> $i { $s = $s + 1 + rec($i) }; $s };
is rec(5), 31, 'the closure calls itself from its loop';

sub caller-frame { my $i = 'mine'; my $s = 'too'; my $r = range(3); "$i $s $r" }
is caller-frame(), 'mine too 3', 'names of the caller stay';

my @threads = (^4).map(-> $t { start { range(50 + $t) } });
is @threads.map(*.result).sum, (^4).map({ (^(50 + $_)).sum }).sum, 'from several threads';

my &steps = -> $m { my $s = 0; for ^$m -> $i { next if $i == 1; last if $i > 3; $s += $i }; $s };
is steps(10), 5, '`next` and `last`';
is steps(2), 0, '... with the last item skipped';

my &while = -> $m { my $s = 0; my $i = 0; while $i < $m { $s += $i; $i++ }; $s };
is while(4), 6, 'a `while` loop';
is while(0), 0, '... that never runs';

my &while-out = -> $m { my $i = 0; while True { last if ++$i >= $m }; $i };
is while-out(4), 4, '... left with `last`';

my &meta = -> $m { my $p = 1; my $t = ''; for ^$m { $p *= 2; $t ~= 'x' }; "$p$t" };
is meta(3), '8xxx', 'other assignment operators';

my &decr = -> $m { my $c = $m; $c--; --$c; $c };
is decr(5), 3, 'decrements without a loop';

my &unset = -> $m { my $u; $u += $m; $u };
is unset(5), 5, '`+=` on a variable without a value';

# a `take` below the closure's loop
sub give($v) { take $v }
my &giver = -> $m { my $i = 0; while $i < $m { give($i); $i++ }; 1 };
is (gather { giver(5) })[^3].join(','), '0,1,2', 'a routine the loop calls takes';
my &giver2 = -> $m { for ^$m -> $i { give($i) }; 1 };
is (gather { giver2(5); giver2(2) }).join(','), '0,1,2,3,4,0,1', '... from a `for`';
my $ran = 0;
my &endless = -> $m { while True { $ran++; give($ran) }; 1 };
is (lazy gather { endless(1) })[^3].join(','), '1,2,3', '... from an endless loop';

my &outer-last = -> $x { $x + 1 };
my $n = 0;
for ^5 { $n = outer-last($n); last if $n == 3 }
is $n, 3, 'a loop around the calls';
