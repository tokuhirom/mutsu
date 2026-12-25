use Test;

# `.rotor` with gaps of either sign, cycles read as they are needed, and
# `:partial`, as Rakudo steps them.

plan 21;

is-deeply (^6).rotor(3 => -3, 2 => 1).List, ((0, 1, 2), (0, 1), (2, 4, 5), (2, 4)),
    'a gap back over a whole list';
is-deeply <a b c d e f g h>.rotor(2 => -2, 1, :partial).List,
    (<a b>, ('a',), <b c>, ('b',), <c d>, ('c',), <d e>, ('d',), <e f>, ('e',),
     <f g>, ('f',), <g h>, ('g',), ('h',)),
    '... with :partial';
is-deeply (^7).rotor(2 => -1, :partial).List,
    ((0, 1), (1, 2), (2, 3), (3, 4), (4, 5), (5, 6), (6,)), 'an overlap keeps the last element alone';
is-deeply (^3).rotor(3, :partial).List, ((0, 1, 2),), ':partial adds no empty list';
is-deeply (^7).rotor(2 => 1).List, ((0, 1), (3, 4)), 'a positive gap skips elements';
is-deeply (^7).rotor(2, 1 => 1).List, ((0, 1), (2,), (4, 5), (6,)), 'a gap for one of two sizes';
is-deeply (^7).rotor(3, :partial).List, ((0, 1, 2), (3, 4, 5), (6,)), 'a short last list';
is-deeply (^7).rotor(3).List, ((0, 1, 2), (3, 4, 5)), '... left out without :partial';
is-deeply [^5].rotor(2 => -1).List, ((0, 1), (1, 2), (2, 3), (3, 4)), 'over an array';
throws-like { (^9).rotor(2 => -3).eager }, X::OutOfRange, 'a gap longer than its list';

# A cycle read as it is needed.
is-deeply (0..*).rotor(1..*).head(3).List, ((0,), (1, 2), (3, 4, 5)), 'an endless range of sizes';
is-deeply (0..*).rotor((1 ... *)).head(3).List, ((0,), (1, 2), (3, 4, 5)), 'an endless sequence';
is-deeply (0..*).rotor((2, 1)).head(3).List, ((0, 1), (2,), (3, 4)), 'a list goes round';
{
    my $taken = 0;
    my $lists = (0..*).rotor(gather { loop { $taken++; take 1 } });
    is $taken, 0, 'a gather of sizes is not run by the call';
    is-deeply $lists.head(2).List, ((0,), (1,)), '... its sizes are used';
    is $taken, 2, '... one per list';
}
{
    my $taken = 0;
    is-deeply (^3).rotor(gather { loop { $taken++; take 1 } }).List, ((0,), (1,), (2,)),
        'an endless cycle over a finite list ends';
    is $taken, 4, '... with one size too many';
}

# Counts known beforehand.
is (1..12).permutations.elems, 479001600, 'the number of permutations is computed';
is (^30).combinations(3).elems, 4060, '... and of combinations';
is (^30).combinations.elems, 1073741824, '... of every size';
