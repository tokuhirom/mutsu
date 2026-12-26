use Test;

# Closures held in variables with `is copy` parameters: the body's stores stay
# in the call.

plan 31;

{
    my &inc = -> $x is copy { $x++; $x };
    is (1, 2, 3).map({ inc($_) }).join(','), '2,3,4', 'an increment';
    my &add = -> $x is copy { $x += 10; $x };
    is (1, 2, 3).map({ add($_) }).join(','), '11,12,13', 'a compound store';
    my &set = -> $x is copy { $x = $x * 2; $x + 1 };
    is (1, 2, 3).map({ set($_) }).join(','), '3,5,7', 'a store';
    my &tail = -> $x is copy { $x = 5 };
    is (tail(1), tail(2)).join(','), '5,5', 'a store as the value';
    my &plain = -> $x is copy { $x };
    is (plain(1), plain('a')).join(','), '1,a', 'no store';
    my &two = -> $a is copy, $b { $a += $b; $a };
    is (two(1, 2), two(3, 4)).join(','), '3,7', 'next to a plain one';
    my &both = -> $a is copy, $b is copy { $a++; $b--; "$a$b" };
    is (both(1, 2), both(3, 4)).join(','), '21,43', 'two of them';
    my &cond = -> $x is copy { $x = 0 if $x < 0; $x };
    is (cond(-1), cond(1), cond(-3)).join(','), '0,1,0', 'under a condition';
    my &loop = -> $n is copy { my $s = 0; while $n > 0 { $s += $n; $n-- }; $s };
    is (loop(3), loop(4)).join(','), '6,10', 'in a loop';
}

{
    my $v = 1;
    my &inc = -> $x is copy { $x++; $x };
    inc($v) for ^3;
    is $v, 1, "the caller's variable is unchanged";
    my $x = 'outer';
    inc(1) for ^3;
    is $x, 'outer', 'so is one of the same name';
    sub same($x) { inc($x) ~ $x }
    is (same(1), same(2)).join(','), '21,32', "a parameter of the caller's of the same name";
    sub named($q) { my $x = 'mine'; inc($q); my &r = { $x }; r() ~ EVAL('$x') }
    is (named(1), named(2)).join(','), 'minemine,minemine', "the caller's lexical";
    is same(1), 21, 'after which the parameter is still readonly there';
    sub ro($x) { inc(1); $x = 2 }
    dies-ok { ro(1) }, 'a store to it dies';
    my &refuse = -> $x { $x++ };
    dies-ok { refuse(1) }, 'a plain parameter takes no store';
    dies-ok { my &f = -> $x { $x = 3 }; f(1) }, 'nor an assignment';
}

{
    my Int $t = 1;
    my &any = -> $x is copy { $x = 'a'; $x };
    any($t) for ^3;
    is any($t), 'a', "the caller's type does not carry over";
    my &typed = -> Int $x is copy { $x = $x + 1; $x };
    is (typed(1), typed(2)).join(','), '2,3', 'a typed one';
    dies-ok { my &f = -> Int $x is copy { $x = 'a' }; f(1); f(1) }, 'checks its stores';
    my @a = 1, 2;
    my &push = -> $x is copy { $x.push(3); $x.elems };
    is push(@a), 3, 'an array is shared';
    is @a.elems, 3, '... with the caller';
    my &repl = -> $x is copy { $x = [9]; $x.elems };
    is repl(@a), 1, 'but not replaced';
    is @a.elems, 3, '... there';
    my &list = -> $x is copy { my $n = 0; $n++ for $x; $n };
    is list((1, 2, 3)), 1, 'a list is one item';
}

{
    my &inc = -> $x is copy { $x++; $x };
    is (1, 2, 3).map(&inc).join(','), '2,3,4', '.map';
    is (3, 1, 2).sort(-> $x is copy { $x = -$x; $x }).join(','), '3,2,1', '.sort';
    my $c = inc(1);
    $c = 7;
    is inc(1), 2, 'the result is a value';
    my &rec = -> $n is copy { $n-- > 0 ?? rec($n) + 1 !! 0 };
    is rec(5), 5, 'recursion';
    my &w = -> $x is copy { $x = Nil; $x.defined };
    is w(1), False, 'a store of Nil';
    is (Int, 1).map({ inc($_) }).join(','), '1,2', 'a type object';
}
