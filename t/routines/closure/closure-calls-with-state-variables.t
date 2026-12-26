use Test;

# Blocks with `state` variables: each clone of a block keeps its own values
# from one call to the next.

plan 32;

my $k = 10;

sub times-called(&f, *@args) { @args.map({ f($_) }).join(',') }

{
    my &count = -> $a { state $n = 5; $n += $a; $n };
    is (count(1), count(2), count(3)).map(+*).join(','), '11,11,11', 'an initialized state variable, whose container is the answer';
    my &bare = -> $a { state $n; $n++; $n + $a };
    is times-called(&bare, 1, 1, 1), '2,3,4', 'one without an initializer';
    my &capt = -> $a { state $n = $k; $n = $n * 2; $n + $a };
    is times-called(&capt, 0, 0, 0), '20,40,80', 'initialized from a captured variable';
    my &topic = { state $n = 0; $n += $_; $n * 1 };
    is times-called(&topic, 1, 2, 3), '1,3,6', 'in a block over the topic';
    my &two = -> $a { state $x = 1; state $y = 2; $x += $y; $y += $a; "$x/$y" };
    is times-called(&two, 1, 1, 1), '3/3,6/4,10/5', 'two of them';
    my &pair = -> $a { state ($x, $y) = (1, 2); $x += $a; "$x$y" };
    is times-called(&pair, 1, 1), '22,32', 'a declared list';
}

{
    my &some = -> $a { if $a > 1 { state $n = 100; $n++; $n + 0 } else { $a } };
    is times-called(&some, 1, 2, 1, 3), '1,101,1,101', 'one of an inner block, which each call makes anew';
    my &early = -> $a { state $n = 0; $n++; $a ?? $n + 0 !! 'none' };
    is times-called(&early, 1, 0, 1), '1,none,3', 'an answer without the variable';
    my &dies = -> $a { state $n = 0; $n++; die 'no' if $a; $n + 0 };
    try dies(1);
    try dies(1);
    is dies(0), 3, 'a call that died kept its change';
}

{
    my &make = -> $a { my &g = -> $b { state $n = $a; $n += $b; $n + 0 }; &g };
    my &one = make(10);
    my &two = make(20);
    is (one(1), two(1), one(1), two(1)).join(','), '11,21,12,22', 'each clone has its own';
    my &again = &one;
    is again(1), 13, 'another name of the same clone shares it';
    my &copy = &one.clone;
    copy(1);
    is one(1), 14, 'a copy of it does not';
}

{
    my &fact = -> $a { state $depth = 0; $depth++; my $r = $a > 1 ?? fact($a - 1) !! 0; $r + $depth };
    is fact(3), 9, 'a call within a call sees the same variable';
    my &seen = -> $a { state %seen; %seen{$a}++; %seen{$a} + 0 };
    is times-called(&seen, 'x', 'y', 'x', 'x'), '1,1,2,3', 'a state hash';
    my &memo = -> $a { state %c; %c{$a} //= $a * 2; %c.elems };
    is times-called(&memo, 1, 2, 1, 3), '1,2,2,3', 'a memo';
    my &list = -> $a { state @l; @l.push($a); @l.join('') };
    is times-called(&list, 1, 2, 3), '1,12,123', 'a state array';
    my &start = -> $a { state @l = 7, 8; @l[0] += $a; @l.join('-') };
    is times-called(&start, 1, 2), '8-8,10-8', 'an initialized one';
}

{
    my &refill = -> $a { state @l; @l = 0, 1 if @l > 2; @l.push($a); @l.join('') };
    is times-called(&refill, 5, 6, 7, 8), '5,56,567,018', 'an array assigned anew';
    my &counts = -> $a { state %h = a => 1; %h{$a}++; %h.sort.map({ .key ~ .value }).join('') };
    is times-called(&counts, 'a', 'b', 'a'), 'a2,a2b1,a3b1', 'a hash with an initializer';
    my &nested = -> $a { state @l; @l.push($a); my $r = $a > 0 ?? nested($a - 1) !! ''; $r ~ @l.elems };
    is nested(2), '333', 'an array seen from a call within a call';
    sub reads-own { my @l = 9, 9; my %h = z => 1; refill(4) ~ counts('a') ~ @l ~ %h<z> }
    is reads-own(), '014a4b19 91', "a caller's array and hash of the same name";
    my @got;
    my &keeps = -> $a { state @l; @l.push($a); @l };
    @got.push(keeps(1)); keeps(2);
    is @got[0].join(','), '1,2', 'the array handed out is the variable';
}

{
    is (1, 2, 3).map(-> $a { state $n = 0; $n += $a; $n + 0 }).join(','), '1,3,6', '.map';
    is (1, 2, 3).map({ state $n = 0; $n += $_; $n + 0 }).join(','), '1,3,6', '.map over the topic';
    is (1, 2, 3, 4).grep(-> $a { state $n = 0; $n++; $n %% 2 }).join(','), '2,4', '.grep';
    is (1, 1, 2, 2, 1).grep({ state $last = 0; my $new = $_ != $last; $last = $_; $new }).join(','), '1,2,1', '.grep that keeps the last item';
    my @out;
    for ^2 { @out.push: (1, 2).map({ state $n = 0; $n += $_; $n + 0 }).join('') }
    is @out.join(','), '13,13', 'a block made anew starts anew';
}

{
    my $n = 'outer';
    my &hides = -> $a { state $n = 1; $n++; $n + $a };
    sub call-it { my $n = 'caller'; hides(0) ~ hides(0) ~ $n }
    is call-it() ~ $n, '23callerouter', "a caller's variable of the same name";
    my &hands-out = -> $a { state $s = 1; $s };
    my $got := hands-out(0);
    $got = 9;
    is hands-out(0), 9, 'the container handed out is the variable';
    my &text = -> $a { state $s = 'a'; $s ~~ s/$/b/; $s ~ '' };
    is times-called(&text, 1, 1), 'ab,abb', 'a substitution on it';
}

{
    my &anon = -> $a { ++$ };
    is times-called(&anon, 1, 1, 1), '1,2,3', 'an anonymous state variable';
    my &typed = -> $a { state Int $n = 0; $n = $n + $a; $n + 0 };
    is times-called(&typed, 1, 2), '1,3', 'a typed one';
}
