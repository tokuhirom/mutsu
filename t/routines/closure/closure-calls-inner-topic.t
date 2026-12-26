use Test;

# Closures held in variables whose inner blocks read `$_`.

plan 16;

{
    $_ = 'out';
    my &plus = -> $x { (1, 2).map({ $_ + $x }).join(',') };
    is (plus(1), plus(2)).join('|'), '2,3|3,4', 'the element';
    my &outer-topic = -> $x { my &g = -> $y { "$_$x$y" }; g(1) };
    is (outer-topic('a'), outer-topic('b')).join(','), 'outa1,outb1', 'the topic around the closure';
    $_ = 'new';
    is outer-topic('c'), 'newc1', '... which changed';
    sub caller-topic($_) { outer-topic('d') }
    is (caller-topic('mine'), caller-topic('his')).join(','), 'newd1,newd1', "... not the caller's";
    is (1, 2).map({ outer-topic($_) }).join(','), 'new11,new21', "... nor a loop's";
    my &thunk = -> $x { my $b = { "$_$x" }; $b() ~ $b('arg') };
    is (thunk(1), thunk(2)).join(','), 'new1arg1,new2arg2', 'a block called with and without an argument';
    my &sets = -> $x { my &s = -> $y { $_ = $y }; s($x); 0 };
    sets('set');
    is $_, 'set', 'a store into it';
    sets('again') for 1;
    is $_, 'again', '... from a loop';
}

{
    my &chosen = -> $x { given $x { my &g = -> { "<$_>" }; g() } };
    is (chosen(1), chosen(2)).join(','), '<1>,<2>', "a given's topic";
    my &looped = -> $x { my @s; for 1, 2 { @s.push(-> { $_ + $x }) }; @s.map({ $_() }).join('/') };
    is (looped(1), looped(10)).join(','), '2/3,11/12', "a loop's topic";
    my &deep = -> $x { (1, 2).map({ my $o = $_; (3, 4).map({ $_ * $o + $x }).join('/') }).join(',') };
    is (deep(0), deep(1)).join('|'), '3/4,6/8|4/5,7/9', 'a topic in a topic';
    my &by = -> $x { <bb a ccc>.sort({ .chars * $x }).join(',') };
    is (by(1), by(-1)).join('|'), 'a,bb,ccc|ccc,bb,a', 'a method on the topic';
    my &hash = -> $x { my %h = a => 1, b => 2; %h.keys.sort.map({ %h{$_} * $x }).join(',') };
    is (hash(2), hash(3)).join('|'), '2,4|3,6', 'a key';
    my &greps = -> $x { <ab cd ae>.grep({ /$x/ }).join(',') };
    is (greps('a'), greps('d')).join('|'), 'ab,ae|cd', 'a regex on the topic';
    my &late = -> $x { (1, 2, 3).map({ $_ * $x }) };
    my @l = late(1), late(2);
    is @l.map({ .join(',') }).join('|'), '1,2,3|2,4,6', 'a result read after the call';
    my &tried = -> $x { (1, 0).map({ (try 6 div $_) // $x }).join(',') };
    is (tried('n'), tried('m')).join('|'), '6,n|6,m', 'a try';
}
