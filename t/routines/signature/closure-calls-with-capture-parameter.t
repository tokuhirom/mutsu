use Test;

plan 40;

# A block with a `|c` parameter: the Capture holds the arguments' containers
# (#17497). Each shape is called more than once, since the first call of a body
# may take another path.

sub rw($a is rw) { $a = 7 }
sub plus($a) { $a + 1 }

{
    my $k = 10;
    my &add  = -> |c { c[0] + $k };
    my &size = -> |c { c.elems };
    my &rest = -> $a, |c { $a + c.elems };
    my &on   = -> |c { plus(|c) };
    my &elem = -> |c { plus(c[0]) };
    is (add(1), add(2), add(3)), (11, 12, 13), 'an element as an operand';
    is (size(), size(1), size(1, 2)), (0, 1, 2), 'any number of arguments';
    is (rest(1), rest(1, 5), rest(1, 5, 6)), (1, 2, 3), 'after another parameter';
    is (on(1), on(2)), (2, 3), 'handed on';
    is (elem(1), elem(2)), (2, 3), 'an element handed on';
    is (add($_) for 1..3), (11, 12, 13), 'called with a loop variable';
    is-deeply (1..3).map(-> |c { c[0] + $k }).List, (11, 12, 13), '.map';
    is-deeply (1..4).grep(-> |c { c[0] %% 2 }).List, (2, 4), '.grep';
    is-deeply (3, 1, 2).sort(-> |c { -c[0] }).List, (3, 2, 1), '.sort';
    is (3, 1, 2).max(-> |c { -c[0] }), 1, '.max';
    throws-like { rest() }, Exception, 'a missing argument';
}

# The containers.
{
    my &fwd = -> |c { rw(|c); 1 };
    my &set = -> |c { c[0] = 9; 1 };
    my $x = 1;
    fwd($x);
    is $x, 7, 'a variable handed on';
    $x = 2;
    fwd($x);
    is $x, 7, 'again';
    set($x);
    is $x, 9, 'a store to an element';
    my @a = 1, 2;
    fwd(@a[1]);
    is-deeply @a, [1, 7], 'an element of an array';
    fwd($_) for @a;
    is-deeply @a, [7, 7], 'the topic of a loop over an array';
    my @one = 1;
    fwd(|@one);
    is-deeply @one, [7], 'a slipped array';
    my $c = \($x);
    fwd(|$c);
    is $x, 7, 'the variable in a slipped Capture';
    dies-ok { fwd(3) }, 'a literal has no container';
    dies-ok { for 1..2 { fwd($_) } }, 'nor has the topic of a loop over a Range';
    -> $p { dies-ok { fwd($p) }, 'nor has a readonly parameter' }(3);
    -> $p is copy { fwd($p); is $p, 7, 'an is copy parameter has' }(3);
    my \v = 5;
    dies-ok { fwd(v) }, 'nor has a sigilless name bound to a value';
    my $o = 1;
    { fwd($o) }();
    is $o, 7, 'a variable around the calling block';
    my $n = 1;
    -> |c { fwd(|c) }($n);
    is $n, 7, 'through two Captures';
}

{
    my $x = 1;
    is -> |c { $x = 5; c[0] }($x), 5, 'the body sees a store to the variable';
    my $kept = -> |c { c }($x);
    $x = 6;
    is $kept[0], 6, 'a kept Capture holds the variable';
    my $u;
    -> |c { c[0] = 3 }($u);
    is $u, 3, 'an undefined variable';
    my Int $t = 1;
    dies-ok { -> |c { c[0] = "a" }($t) }, 'its type stays with the variable';
    my @a = 1, 2;
    -> |c { c[0].push(3) }(@a);
    is-deeply @a, [1, 2, 3], 'an array is shared';
    my @m = 1, 2;
    @m.map(-> |c { c[0] = 4 }).eager;
    is-deeply @m, [4, 4], '.map hands over the elements';
}

# Other arguments.
{
    my &all = -> |c { c };
    is-deeply all(1, x => 2), \(1, x => 2), 'a named argument';
    is-deeply all(1), \(1), 'and none';
    is-deeply all((a => 1)), \((a => 1)), 'a positional Pair';
    is-deeply all(|\(1, :y)), \(1, :y), 'a slipped Capture with a named one';
    my &nil = -> |c { c[0].raku };
    is (nil(Nil), nil(Int), nil((1, 2))), ('Nil', 'Int', '(1, 2)'), 'Nil, a type, a list';
    is -> |c { c.elems }(1|2), 1, 'a Junction is one argument';
    dies-ok { -> |c { c = 3 }(1) }, 'the parameter is readonly';
    sub callers() { CALLERS::<c> // 'none' }
    is (-> |c { callers() }(1) for ^2), <none none>, 'a callee does not see it';
    is-deeply (1, 2).map(-> |c { c }).List, (\(1), \(2)), 'a list of Captures';
}
