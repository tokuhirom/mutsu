use Test;

# Closures held in variables that write or hand out a captured `$` variable,
# build arrays and hashes, or test a type.

plan 34;

sub reads($x) { my $k = $x; my &f = { $k }; f() }
sub writes($x) { my $k = 0; my &f = { $k = $x }; f(); f(); $k }
sub both($x) { my $k = $x; my &f = -> $y { $k = $k + $y; $k }; f(1); f(2); $k }

is (1, 2, 3).map({ reads($_) }).join(','), '1,2,3', 'a captured variable is the value';
is (1, 2, 3).map({ writes($_) }).join(','), '1,2,3', 'a store to one';
is (1, 2, 3).map({ both($_) }).join(','), '4,5,6', 'a store and a read';

{
    my $k = 1;
    my &hand = -> $x { $k };
    my $seen;
    $seen = hand(1) for ^3;
    $k = 5;
    is $seen, 1, 'the value handed out is not the variable';
    is hand(1), 5, 'and the next call sees the new one';
    my &set = -> $x { $k = $x };
    set($_) for 1 .. 4;
    is $k, 4, 'the last store wins';
    is (set(9) + 1), 10, 'an assignment gives its value';
    my Int $t = 1;
    my &typed = -> $x { $t = $x };
    typed($_) for 1 .. 3;
    is $t, 3, 'a typed variable is written';
    dies-ok { typed('a') }, 'and its type checked';
    is $t, 3, 'the failed store changes nothing';
    my $a = 1;
    my &arr = -> $x { $a = $x };
    arr($_) for 1 .. 3;
    arr([1, 2]);
    is-deeply $a, [1, 2], 'an array is stored';
    arr(Nil);
    nok $a.defined, 'Nil resets it';
    sub ro($p) { my &w = -> $x { $p = $x }; w(2) }
    dies-ok { ro(1) }, 'a readonly parameter is not written';
    my $d is default(7) = 1;
    my &df = -> $x { $d = $x };
    df($_) for 1 .. 3;
    df(Nil);
    is $d, 7, 'Nil restores the default';
}

{
    my &lst = -> $x { ($x, $x) };
    my &arry = -> $x { [$x, 1] };
    my &hsh = -> $x { { a => $x } };
    my $r;
    $r = lst(3) for ^3;
    is-deeply $r, (3, 3), 'a list of a parameter';
    $r = arry(3) for ^3;
    is-deeply $r, [3, 1], 'an array of one';
    $r[0] = 9;
    is-deeply arry(3), [3, 1], 'each call makes its own';
    $r = hsh(3) for ^3;
    is-deeply $r, { a => 3 }, 'a hash of one';
    my &one = -> $x { [$x] };
    is-deeply one((1, 2)), [(1, 2),], 'a list in a variable stays one element';
}

{
    my &isint = -> $x { $x ~~ Int };
    is (1, 'a', 2.5, Int, True).map({ isint($_) }).join(','), 'True,False,False,True,True', 'a type test';
    my &nostr = -> $x { $x !~~ Str };
    is (1, 'a').map({ nostr($_) }).join(','), 'True,False', 'a negated one';
    class Even { method ACCEPTS($n) { $n %% 2 } }
    my &even = -> $x { $x ~~ Even };
    is (1, 2, 4).map({ so even($_) }).join(','), 'False,True,True', 'a class with an ACCEPTS of its own';
    subset Small of Int where * < 5;
    my &small = -> $x { $x ~~ Small };
    is (1, 7, 'a').map({ small($_) }).join(','), 'True,False,False', 'a subset';
    'keep' ~~ /k(.)/;
    isint(1) for ^3;
    is ~$/, 'ke', 'a type test leaves $/ alone';
    my &branch = -> $x { $x ~~ Int ?? 'i' !! $x ~~ Str ?? 's' !! 'o' };
    is (1, 'a', 2.5).map({ branch($_) }).join(','), 'i,s,o', 'tests in a conditional';
    role R { }
    my &does = -> $x { $x ~~ R };
    is (1, 1 but R).map({ does($_) }).join(','), 'False,True', 'a role';
    my \T = Int;
    my &sig = -> $x { $x ~~ T };
    is (1, 'a').map({ sig($_) }).join(','), 'True,False', 'a term that holds a type';
}

{
    # The list boxes its elements' variables: the caller's variable of the
    # same name must not become one of them.
    my $x = 'outer';
    sub same-name($q) {
        my $x = 'inner';
        my &pair = -> $x { ($x, 1) };
        pair(1);
        pair(2);
        my &read = { $x };
        EVAL('$x') ~ read();
    }
    is same-name(1), 'innerinner', 'a boxed parameter stays in its call';
    my &two = -> $x { my @l = ($x, $x); $x };
    is (1, 2, 3).map({ two($_) }).join(',') ~ $x, '1,2,3outer', 'and next to a variable of the body';
}

{
    # Each element's result is the value then, not the variable.
    my $k = 1;
    is (1, 2, 3).map({ $k += $_ }).join(','), '2,4,7', 'a running total';
    is (1, 2, 3).map(-> $x { $k = $x }).sum, 6, 'a store per element';
    my @kept = (1, 2, 3).map({ $k = $_ });
    $k = 9;
    is @kept.join(','), '1,2,3', 'the results are kept';
    is (1, 2, 3, 4).grep({ $k = $_ %% 2 }).join(','), '2,4', 'grep';
    is (3, 1, 2).sort({ $k = -$_ }).join(','), '3,2,1', 'sort';
}
