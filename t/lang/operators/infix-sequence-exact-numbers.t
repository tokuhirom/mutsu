use v6;
use Test;

plan 38;

# Numbers a Num cannot hold keep every digit.
is-deeply (2**70, 2**71 ... 2**73).tail, 2**73, 'arithmetic steps past 2**64 stay Int';
is-deeply (3, 18446744073709551619 ... 55340232221128654851).List,
    (3, 18446744073709551619, 36893488147419103235, 55340232221128654851), 'a step past 2**64';
is-deeply (2**70, 2**71, 2**72 ... 2**75).List, (70..75).map(2 ** *).List, 'a geometric sequence of big Ints';
is-deeply (2**75, 2**74, 2**73 ... 2**70).map(*.Int).List, (70..75).reverse.map(2 ** *).List, 'halving big Ints is exact';
is-deeply (3**50, 3**51, 3**52 ... *)[^5].List, (50..54).map(3 ** *).List, 'an endless one';
is-deeply (1, 10**10, 10**20 ... 10**45).List, (0, 10 ... 40).map(10 ** *).List, 'an end between two terms';
is-deeply (1, -(10**10), 10**20 ... 10**40).List,
    (1, -(10**10), 10**20, -(10**30), 10**40), 'alternating signs';

# A lone big seed counts towards the end.
is-deeply (2**70 ... 2**70 + 3).List, (2**70 <<+<< (0, 1, 2, 3)), 'up from a big Int';
is-deeply (2**70 + 3 ... 2**70).List, (2**70 <<+<< (3, 2, 1, 0)), 'down from a big Int';
is-deeply (2**70 + 3 ...^ 2**70).List, (2**70 <<+<< (3, 2, 1)), 'down without the end';
is (2**70 ... 2**70 + 20000).elems, 20001, 'a long one';

# Fractions beside a big Int, or finer than a Num tells apart.
is +(10**40, 10**40 - 0.25 ... 10**40 - 1), 5, 'quarters below 10**40';
is-deeply (2**60, 2**60 + 0.5 ... 2**60 + 1).List, (2**60, 2**60 + 0.5, 2**60 + 1.0), 'halves above 2**60';
is-deeply (1/3**30, 1/3**29, 1/3**28 ... 1/3**25).List, (25..30).reverse.map({ 1/3**$_ }).List, 'tiny fractions';
is-deeply (FatRat.new(1, 3), FatRat.new(2, 3) ... 2).List, (1..6).map({ FatRat.new($_, 3) }).List, 'FatRat terms stay FatRat';

# The end lies on the wrong side.
is-deeply (2**70, 2**70 + 1 ... 2**70 - 1).List, (), 'an end below rising seeds';
is-deeply (2**70 + 5, 2**70 + 4 ... 2**70 + 9).List, (), 'an end above falling seeds';
is-deeply (2**70, 2**70 ... 2**70 + 1).List, (), 'equal seeds below the end';
throws-like { (2**70, 2**71, 2**73 ... 2**75).eager }, X::Sequence::Deduction, 'no pattern';

# Closures and conditions as the end.
is-deeply (2**70, 2**71 ... * > 2**72).List, (2**70 <<*<< (1, 2, 3, 4, 5)), 'a condition as the end';

# The end is a variable, and more values follow it.
{
    my $end = 4;
    is-deeply (1, 2, 3 ... $end, 7).List, (1, 2, 3, 4, 7), 'a variable as the end before more values';
    is-deeply (1, 2, 3 ...^ $end, 7, 8).List, (1, 2, 3, 7, 8), '... without the end';
    is-deeply (1, 2, 3 ^... $end, 7).List, (2, 3, 4, 7), '... without the first';
    is-deeply (1, 2, 3 ^...^ $end, 7).List, (2, 3, 7), '... without both';
    my @r = 1, 2 ... $end, 7;
    $end = 5;
    is-deeply @r, [1, 2, 3, 4, 7], 'the stored values do not follow the variable';
}

# The seeds come from an Array whose elements a list holds too.
{
    my @s = 1, 4, 7;
    my $held = (|@s, 10);
    is-deeply (|@s ...^ 4).List, (1,), 'the end is found among the seeds';
    is-deeply (|@s ... 13).List, (1, 4, 7, 10, 13), 'the seeds go on by their step';
    is-deeply (|@s ... *)[^5].List, (1, 4, 7, 10, 13), '... without end';
    my @e = 5, 6;
    my $both = (|@s, |@e);
    is-deeply (1, 2 ... |@e).List, (1, 2, 3, 4, 5, 6), 'a slipped Array as the end and what follows';
    my @w = 'a', 'b';
    my $words = (|@w, 'z');
    is-deeply (|@w ... 'e').List, ('a', 'b', 'c', 'd', 'e'), 'strings';
}

# Ordinary sequences are as before.
is-deeply (1, 3 ... 9).List, (1, 3, 5, 7, 9), 'small Ints';
is-deeply (0, 0.1 ... 0.3).List, (0, 0.1, 0.2, 0.3), 'small Rats';
is-deeply (81, 27, 9 ... 1).List, (81, 27.0, 9.0, 3.0, 1.0), 'a shrinking geometric sequence';
is-deeply (1, 2, 4 ... 2**70).tail, 2**70, 'doubling up to a big Int';
is-deeply (1e0, 2e0 ... 4e0).List, (1e0, 2e0, 3e0, 4e0), 'Nums';
is-deeply (5 ... 1).List, (5, 4, 3, 2, 1), 'a lone seed counts down';
is-deeply (1, 1 ...^ 1).List, (), 'the first seed is the end';
is-deeply (1, 2 ... 5.5).List, (1, 2, 3, 4, 5), 'an end between two terms of Ints';
