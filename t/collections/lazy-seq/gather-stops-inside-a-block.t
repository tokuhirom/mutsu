use Test;

# A lazy gather stops at a `take` until its next element is asked for. A block
# or branch around that `take` has not ended: it goes on where it stopped,
# with the variables it declared (#23440).

plan 18;

{
    my $g := gather { for ^2 { { my $y = 5; take $y; take $y + 1 } } }
    is $g[0], 5, 'a bare block in a loop';
    is $g[1], 6, '... keeps its variable';
    is $g[2], 5, '... and starts afresh in the next iteration';
    is $g.elems, 4, '... with all elements';
}
{
    my $g := gather { if 1 { my $y = 5; take $y; $y++; take $y }; take 9 }
    is-deeply ($g[0], $g[1], $g[2]), (5, 6, 9), 'an if branch goes on, not from its start';
}
{
    my $x = 3;
    my $g := gather { { my $x = 5; take $x; $x++; take $x }; take $x }
    is-deeply ($g[0], $g[1], $g[2]), (5, 6, 3), 'the enclosing variable after the block';
}
{
    my $x = 3;
    my $g := gather { if 1 { my $x = 5; take $x; $x++; take $x }; take $x }
    is-deeply ($g[0], $g[1], $g[2]), (5, 6, 3), '... and after a branch';
}
{
    my $g := gather {
        my $x = 0;
        while $x++ < 2 { my $x = 5; take $x; take $x + 1 }
    }
    is-deeply ($g[0], $g[1], $g[2], $g[3]), (5, 6, 5, 6), 'a while body';
    is $g.elems, 4, '... with all elements';
}
{
    my @log;
    my $g := gather {
        { ENTER @log.push('enter'); LEAVE @log.push('leave'); take 1; take 2 }
        take 3;
    }
    is $g[0], 1, 'a block with phasers';
    is-deeply @log, ['enter'], 'LEAVE does not run while the block is stopped';
    is $g[1], 2, '... which goes on';
    is $g[2], 3, '... and ends';
    is-deeply @log, ['enter', 'leave'], '... running each phaser once';
}
{
    my $g := gather { { my @a = 1, 2; take @a[0]; @a.push(3); { my $q = 4; take $q; take $q + 1 }; take @a.elems } }
    is-deeply ($g[0], $g[1], $g[2], $g[3]), (1, 4, 5, 3), 'nested blocks';
}
{
    my $g := gather { { my $y = 5; my &f = { $y++ }; take $y; f(); take $y; f(); take $y } }
    is-deeply ($g[0], $g[1], $g[2]), (5, 6, 7), 'a variable a closure writes';
}
{
    my $g := gather { { sub h { 7 }; take h(); take h() + 1 } }
    is-deeply ($g[0], $g[1]), (7, 8), 'a routine of the block';
}
{
    my $g := gather { { my $y = 5; my $z = 10 + (take $y); take $z } }
    is-deeply ($g[0], $g[1]), (5, 15), 'a take in the middle of an expression';
}
