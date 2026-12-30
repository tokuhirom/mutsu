use Test;

plan 13;

# A pull of a lazy gather that a `take` of a handler or a phaser satisfies goes
# on after the block it belongs to (#25704).

is (lazy gather { CATCH { default { take 7; take 8 } }; take 1; die "a" })[^3], '1 7 8',
    'the `CATCH` of the body';
is (lazy gather { try { take 1; die "a"; CATCH { default { take 7; take 8 } } }; take 3 })[^4],
    '1 7 8 3', '... of a `try` in it';
is (lazy gather { CATCH { default { take 7; take 8; .resume } }; take 1; die "a"; take 2 })[^4],
    '1 7 8 2', '... that resumes';
is (lazy gather { for 1..2 { CATCH { default { take 7; take 8 } }; take $_; die "a" }; take 3 })[^7],
    '1 7 8 2 7 8 3', '... in a loop';
is (lazy gather { CATCH { default { loop { take 7 } } }; take 1; die "a" })[^4], '1 7 7 7',
    '... that never ends';
is (lazy gather {
        { take 1; next-of; take 2; CONTROL { when CX::Warn { take 7; take 8; .resume } } }; take 3
    })[^5], '1 7 8 2 3', 'a `CONTROL`';
sub next-of { warn "w" }

is (lazy gather { { LEAVE { take 7; take 8 }; take 1 }; take 3 })[^4], '1 7 8 3',
    'the `LEAVE` of a block';
is (lazy gather { LEAVE { take 7; take 8 }; take 1 })[^3], '1 7 8', '... of the body';
is (lazy gather { { KEEP { take 7; take 8 }; take 1; 1 }; take 3 })[^4], '1 7 8 3', 'a `KEEP`';
is (lazy gather { if 1 { LEAVE { take 7; take 8 }; take 1 }; take 3 })[^4], '1 7 8 3',
    'the `LEAVE` of a branch';
{
    my @ran;
    my \g = lazy gather { { LEAVE take 7; take 1 }; @ran.push: 'x'; take 3 };
    is g[1], 7, 'what the `LEAVE` takes';
    is-deeply @ran, [], '... stops the body after its block';
}
{
    my $x = 1;
    my \g = gather { let $x = 9; for 1..2 { take $_ } };
    g.eager;
    is $x, 1, 'a `let` of a body that ends in a loop is undone';
}
