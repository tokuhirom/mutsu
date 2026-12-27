use v6;
use Test;

# A `.map`, a `.grep` or a gather nothing has read yet is read by the built-in
# that looks into it, also when it is an element or an operand.

plan 34;

sub two() { (1, 2).map({ $_ }) }
sub three() { (1..3).map({ $_ }) }
sub gathered() { gather { take 1; take 2 } }

is ([~] three, 5), '1 2 35', '[~] of a .map and a number';
is ([~] 5, three), '51 2 3', '... the other way round';
is ([~] gathered, 5), '1 25', '[~] of a gather';
is ([+] gathered, 5), 7, '[+] of a gather';
is ([*] two, gathered), 4, '[*] of two of them';
is ([R~] two, 5), '51 2', '[R~]';
is ([~] (two, 5), 6), '1 2 56', 'a list with a .map in it';
is-deeply ([\~] gathered, 5).tail, '1 25', '[\~]';
is-deeply ([\+] gathered, 5, 6).tail(2), (7, 13), '[\+]';
is-deeply ([max] gathered, 1).List, (1, 2), '[max]';
nok ([eq] gathered, '1'), '[eq]';
ok ([||] (1, 2).grep(* > 4), 5) == 5, '[||] of an empty .grep answers the next';

is-deeply (three, two).sort.map(*.List).List, ((1, 2), (1, 2, 3)), '.sort';
is-deeply (three, two).min.List, (1, 2), '.min';
is-deeply (three, (1, 4).map({ $_ })).max.List, (1, 4), '.max';
is (gathered, 5).sum, 7, '.sum';
my @held = gathered, 5;
is @held.sum, 7, '.sum of an array';
is (three, 5).Set.elems, 4, '.Set';
is (gathered, 5).SetHash.elems, 3, '.SetHash';
is (three, 5).Bag.elems, 4, '.Bag';
is (three, 5).BagHash{2}, 1, '.BagHash';
is (three, 5).Mix.elems, 4, '.Mix';
is-deeply (two, 3).Hash.keys.List, ('1 2',), '.Hash';
is (gathered, 5).fmt('%s', '|'), '1 2|5', '.fmt';
is (two, 5).tree.gist, '((1 2) 5)', '.tree';
is (two, 5).deepmap(* + 1).gist, '((2 3) 6)', '.deepmap';
is-deeply ((two, 5) X~ 'a').List, ('1 2a', '5a'), 'X~';
is-deeply ((two, 5) Z~ <a b>).List, ('1 2a', '5b'), 'Z~';

{
    my $seq = two;
    nok $seq eqv 5, 'a Seq is not eqv a number';
    lives-ok { $seq.List }, '... and is left to its reader';
}
{
    my $calls = 0;
    my $seq = (1, 2).map({ $calls++; $_ });
    is-deeply ([,] $seq, 3).elems, 2, '[,] takes the Seq itself';
    is $calls, 0, '... unread';
    my $same = $seq;
    ok ([===] $seq, $same), '[===] compares the Seq itself';
    is $calls, 0, '... unread';
}
