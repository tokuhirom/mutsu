use v6;
use Test;

# `.tree`, `.flat` of a List, `.hyper` and `.race` run the callback of an
# unread `.map` / `.grep` (or a gather) when their result is read, not at the
# call (#24307).

plan 40;

my $n = 0;
sub seq() { $n = 0; (1..3).map({ $n++; $_ }) }
sub pairs-seq() { $n = 0; (1..3).map({ $n++; ($_, $_) }) }

{
    my $t = pairs-seq().tree;
    is $n, 0, '.tree runs nothing at the call';
    is $t[0].^name, 'Seq', 'an element is treed when it is read';
    is $n, 1, 'and only that one was read';
    is $t.raku, '$(($((1, 1).Seq), $((2, 2).Seq), $((3, 3).Seq)).Seq)', 'the whole tree';
}
{
    my $t = pairs-seq().tree(1);
    is $n, 0, '.tree(1) runs nothing at the call';
    is $t.raku, '$(((1, 1), (2, 2), (3, 3)).Seq)', '.tree(1) leaves the elements alone';
}
is (1..2).map({ (1, (2, $_)) }).tree(*).raku,
    '$(($((1, $((2, 1).Seq)).Seq), $((1, $((2, 2).Seq)).Seq)).Seq)', '.tree(*) goes all the way';
{
    my $s = seq();
    is $s.tree(0).^name, 'Seq', '.tree(0) is the receiver';
    is $n, 0, 'which stays unread';
    is-deeply $s.list, (1, 2, 3), 'and readable';
}
is pairs-seq().tree(*.join("|")), "1 1|2 2|3 3", '.tree with one closure';
is pairs-seq().tree(*.join("|"), *.sum), "2|4|6", '.tree with two closures';
{
    my $s = seq();
    is $s.tree(*.elems), 3, 'a closure that counts the receiver';
    is-deeply $s.list, (1, 2, 3), 'leaves it readable';
}
is gather { take ($_, $_) for 1..3 }.tree(*.join("|"), *.join(",")), "1,1|2,2|3,3",
    '.tree of a gather with two closures';
is gather { take $_ for 1..3 }.tree(*.join), "123", '.tree of a gather with one closure';
is gather { take $_ for 1..* }.tree[2], 3, '.tree of an endless gather';

{
    my $f = (4, seq()).flat;
    is $n, 0, '.flat of a List runs nothing at the call';
    is $f[0], 4, 'its first element';
    is $n, 0, 'comes before the unread Seq';
    is $f[1], 1, 'the next one';
    is $n, 1, 'is the first of the Seq';
    is-deeply $f.list, (4, 1, 2, 3), 'all of them';
}
is-deeply (((1..2).map({ $n++; $_ }), 5), seq(), [7, 8]).flat.List, (1, 2, 5, 1, 2, 3, 7, 8).List,
    'nested unread Seqs and an Array';

for <hyper race> -> $how {
    my $h = seq()."$how"();
    is $n, 0, ".$how runs nothing at the call";
    ok ?$h, 'nor for its truth';
    ok $h.raku.contains('configuration'), 'nor for .raku';
    is $n, 0, 'none of these read it';
    is $h.map(* + 1).sum, 9, "a .map over the .$how";
    is $n, 3, 'reads all of it';
}
is-deeply seq().hyper.race.list, (1, 2, 3), '.hyper.race has the elements';
{
    my $s = seq();
    throws-like { $s.race(:0batch) }, X::Invalid::Value, 'a refused adverb';
    is-deeply $s.list, (1, 2, 3), 'does not spend the Seq';
}
{
    my $s = seq();
    $s.hyper;
    throws-like { $s.list.elems }, X::Seq::Consumed, '.hyper spends the Seq';
}
