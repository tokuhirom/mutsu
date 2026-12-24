use Test;

# LEAVE, KEEP and UNDO of a loop body are one queue, run in reverse
# declaration order (#23527).

plan 7;

sub order(&code) {
    my @*LOG;
    code();
    @*LOG.join(' ')
}

is order({ for 1..2 { UNDO @*LOG.push: 'u'; LEAVE @*LOG.push: 'l'; Nil } }),
    'l u l u', 'UNDO written before LEAVE runs after it';
is order({ for 1..2 { LEAVE @*LOG.push: 'l'; UNDO @*LOG.push: 'u'; Nil } }),
    'u l u l', 'and the other way around';
is order({ for 1..2 { KEEP @*LOG.push: 'k'; LEAVE @*LOG.push: 'l'; 1 } }),
    'l k l k', 'KEEP written before LEAVE';
is order({ for 1..2 { LEAVE @*LOG.push: 'a'; KEEP @*LOG.push: 'k'; LEAVE @*LOG.push: 'b'; 1 } }),
    'b k a b k a', 'KEEP between two LEAVE';
is order({ for 1..2 { UNDO @*LOG.push: 'u'; LEAVE @*LOG.push: 'l'; next } }),
    'l u l u', 'an iteration left by next';
is order({ for 1..2 { UNDO @*LOG.push: 'u'; LEAVE @*LOG.push: 'l'; last } }),
    'l u', 'a loop left by last';
is order({ my $i = 0; while $i++ < 2 { UNDO @*LOG.push: 'u'; LEAVE @*LOG.push: 'l'; Nil } }),
    'l u l u', 'a while loop';
