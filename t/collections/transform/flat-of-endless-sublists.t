use v6;
use Test;

# `.flat` of a list that holds an endless list reads it as the answer is read
# (#25731).

plan 27;

is-deeply (0, 1..Inf).flat.head(4).List, (0, 1, 2, 3), 'an endless Range';
is-deeply ((1, 2), 3..Inf).flat[1, 5], (2, 6), 'after a list';
is-deeply ((1..Inf).list, 1).flat.head(2).List, (1, 2), '.list of one, first';
is-deeply (0, (1..Inf).list).flat.head(4).List, (0, 1, 2, 3), 'and last';
is-deeply (0, (1..Inf).map({ $_ })).flat.head(4).List, (0, 1, 2, 3), 'a .map over one';
is-deeply ((1, 2), (3..Inf).map(* * 2)).flat[3], 8, 'with a WhateverCode';
is-deeply (0, 1 xx *).flat.head(3).List, (0, 1, 1), 'xx *';
is-deeply (0, (1, 1, * + * ... *)).flat.head(6).List, (0, 1, 1, 2, 3, 5), 'a sequence';
is-deeply (0, [\+] 1..*).flat.head(4).List, (0, 1, 3, 6), 'a triangle reduction';
is-deeply (0, (1, [2, 3], 4..Inf)).flat.head(6).List, (0, 1, 2, 3, 4, 5), 'nested in a list';
is-deeply (0, ((1, 2..Inf),)).flat.head(4).List, (0, 1, 2, 3), 'nested deeper';
is-deeply (0, 'a b'.words, 1..Inf).flat.head(5).List, (0, 'a', 'b', 1, 2), 'after a Seq';
is-deeply (0, gather { loop { take $++ } }).flat.head(3).List, (0, 0, 1), 'a gather';
is-deeply (0, lazy gather { take 1; take 2 }).flat.head(5).List, (0, 1, 2), 'a lazy gather that ends';
is-deeply (0, (1..3).map({ $_ }).lazy).flat.List, (0, 1, 2, 3), 'a lazy .map that ends';
is-deeply (0, lazy <a b>).flat.elems, 3, 'a lazy list that ends';
is-deeply flat(0, (1..Inf).list).head(4).List, (0, 1, 2, 3), 'the routine';
is-deeply flat(0, (1..Inf).map({ $_ })).head(4).List, (0, 1, 2, 3), 'the routine over a .map';
is-deeply (0, $(1..Inf)).flat.elems, 2, 'an itemized Range is one element';
nok (0, (1..Inf).map({ $_ })).flat.is-lazy, 'the answer is not lazy';
isa-ok (0, 1..Inf).flat, Seq, 'it is a Seq';

{
    my $l = (0, (1..Inf).map({ $_ }));
    is-deeply $l.flat.head(3).List, (0, 1, 2), 'a list in a scalar';
    my @x := (0, (1..*).lazy);
    is-deeply @x.flat.head(3).List, (0, 1, 2), 'a list bound to an array';
}
{
    my $n = 0;
    my $s = (0, (1..Inf).map({ $n++; $_ })).flat;
    is $n, 0, 'nothing is read at the call';
    is-deeply $s.head(3).List, (0, 1, 2), 'the head';
    is $n, 2, 'reads what it needs';
}
{
    my @a = 1, 2;
    for (@a, 1..Inf).flat { $_++; last if ++$ == 2 }
    is-deeply @a, [2, 3], 'the elements of an array are its containers';
}
