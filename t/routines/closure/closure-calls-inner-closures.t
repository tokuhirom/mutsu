use Test;

# Closures held in variables whose body makes closures of its own.

plan 34;

{
    my &pick = -> $x { (1, 2, 3).grep({ $_ > $x }).join(',') };
    is (pick(1), pick(2), pick(0)).join('|'), '2,3|3|1,2,3', 'grep over a parameter';
    my &scale = -> $x { (1, 2).map(* * $x).join(',') };
    is (scale(1), scale(2), scale(3)).join('|'), '1,2|2,4|3,6', 'a WhateverCode';
    my &make = -> $x { -> $y { $x + $y } };
    my @f = (1, 2, 3).map({ make($_) });
    is @f.map({ $_(10) }).join(','), '11,12,13', 'closures that outlive the call';
    my &block = -> $x { { $x } };
    my @b = (1, 2, 3).map({ block($_) });
    is @b.map({ $_ ~~ Callable ?? $_() !! $_ }).join(','), '1,2,3', 'a bare block';
    my &deep = -> $x { (1, 2).map(-> $y { (1, 2).map(-> $z { $x * 100 + $y * 10 + $z }).join(',') }).join(';') };
    is (deep(1), deep(2)).join('|'), '111,112;121,122|211,212;221,222', 'two levels';
}

{
    my $k = 10;
    my &outer = -> $x { (1, 2).map({ $_ + $x + $k }).join(',') };
    is (outer(1), outer(2)).join('|'), '12,13|13,14', 'an outer variable';
    $k = 20;
    is outer(1), '22,23', '... which changed';
    my &store = -> $x { (1, 2).map({ $k += $_ * $x }).join(',') };
    is (store(1), store(2)).join('|'), '21,23|25,29', '... and one it stores into';
    is $k, 29, '... which sees it';
    my @seen;
    my &push = -> $x { (1, 2).map({ @seen.push($_ * $x) }); 0 };
    push($_) for 1, 2;
    is @seen.join(','), '1,2,2,4', 'an outer array';
    my %h;
    my &fill = -> $x { ('a', 'b').map({ %h{$_} = $x }); 0 };
    fill($_) for 1, 2;
    is %h.sort.map({ .key ~ .value }).join(','), 'a2,b2', 'an outer hash';
}

{
    my &make = -> $x { -> $y { $x + $y } };
    my $x = 'outer';
    my &f = make(1);
    is f(2), 3, 'its own $x, not the one around the call';
    sub caller-x($q) { my $x = 'mine'; make($q)(1) ~ $x }
    is (caller-x(1), caller-x(2)).join(','), '2mine,3mine', '... nor the caller\'s';
    sub factory($n) { -> $x { (1, 2).map({ $_ + $x + $n }).join(',') } }
    my &one = factory(100);
    my &two = factory(200);
    is (one(1), two(1), one(2), two(2)).join('|'), '102,103|202,203|103,104|203,204', 'two of one factory';
    sub nested-n($n) { one($n) }
    is (nested-n(5), nested-n(6)).join('|'), '106,107|107,108', 'called where the name is taken';
    my @subs;
    for 1 .. 3 -> $i { @subs.push(-> $x { (1,).map({ $_ + $x + $i }).join }) }
    is @subs.map({ $_(10) }).join(','), '12,13,14', 'a variable of a loop';
}

{
    sub early($n) { my &f = -> $x { (1, 2, 3).map({ return "r$_" if $_ == $x }); 0 }; f($n); 'end' }
    is (early(2), early(3), early(9)).join(','), 'r2,r3,end', 'return in an inner block';
    my &first = -> $x { (1, 2, 3).first({ $_ == $x }) };
    is (first(2), first(3)).join(','), '2,3', 'first';
    my &sorted = -> $x { (3, 1, 2).sort({ $_ * $x }).join(',') };
    is (sorted(1), sorted(-1)).join('|'), '1,2,3|3,2,1', 'sort';
    my &counted = -> $x { my $n = 0; (1, 2, 3).map({ $n++ if $_ > $x }).eager; $n };
    is (counted(0), counted(2)).join(','), '3,1', "a variable of the body's";
    my &stated = -> $x { (1, 2, 3).map({ state $s = 0; $s += $_; $s }).join(',') };
    is (stated(0), stated(0)).join('|'), '1,3,6|1,3,6', 'a state variable of the inner block';
    my &topic = { (1, 2).map(* + $_).join(',') };
    is (topic(1), topic(2)).join('|'), '2,3|3,4', 'the topic';
    $_ = 'mine';
    my &keeps = -> $x { (1, 2).map({ $_ + $x }).join(',') };
    keeps(1) for ^3;
    is $_, 'mine', "the caller's topic";
    my &self-ref = -> $n { $n > 0 ?? (1,).map({ self-ref($n - 1) + 1 }).join.Int !! 0 };
    is self-ref(4), 4, 'recursion through an inner block';
    my &tries = -> $x { my $r = try { die "no$x"; 1 }; $r // $!.message };
    is (tries(1), tries(2)).join(','), 'no1,no2', 'try';
    my &lazy = -> $x { (1 .. 5).map({ $_ * $x }) };
    my @l = lazy(2), lazy(3);
    is @l.map(*.join(',')).join('|'), '2,4,6,8,10|3,6,9,12,15', 'a lazy result read later';
    my &evals = -> $x { (1,).map({ EVAL '$x + $_' }).join };
    is (evals(1), evals(2)).join(','), '2,3', 'EVAL in an inner block';
}

{
    my &local = -> $x { my &g = -> $y { $x + $y }; g(1) + g(2) };
    is (local(1), local(2)).join(','), '5,7', 'a closure in a variable of the body';
    my &count = -> $x { my $n = $x; my &inc = { $n++ }; inc(); inc(); $n };
    is (count(1), count(5)).join(','), '3,7', 'which stores into another';
    my &counter = -> $x { my $n = $x; -> { ++$n } };
    my @c = counter(1), counter(10);
    is (@c[0](), @c[0](), @c[1](), @c[0]()).join(','), '2,3,11,4', 'counters of their own';
    my $n = 'outer';
    is count(1) ~ $n, '3outer', "the caller's variable of the same name";
    sub named($n) { count(1) ~ $n }
    is (named('p'), named('q')).join(','), '3p,3q', "or parameter";
    my &fact = -> $x { my &f = -> $k { $k < 2 ?? 1 !! $k * f($k - 1) }; f($x) };
    is (fact(3), fact(5)).join(','), '6,120', 'a recursive one';
    my &typed = -> $x { my Int $t = $x; my &s = { $t = 'a' }; try s(); $t };
    is (typed(1), typed(2)).join(','), '1,2', 'a typed variable keeps its type';
}
