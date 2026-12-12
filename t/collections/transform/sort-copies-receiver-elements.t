use Test;

# `.sort` on an Array returns a new Seq of the sorted elements; the receiver
# keeps its order and its element containers (#21155: the sort works on a
# copy of the elements, not on the receiver's element vector).

plan 6;

my @a = 3, 1, 2;
is-deeply @a.sort.List, (1, 2, 3), 'sort with no comparator';
is-deeply @a.sort({ $^b <=> $^a }).List, (3, 2, 1), 'sort with a comparator';
is-deeply @a.sort(-*).List, (3, 2, 1), 'sort with a key extractor';
is-deeply @a.sort(:k).List, (1, 2, 0), 'sort :k';
is-deeply @a, [3, 1, 2], 'the receiver keeps its order';

my @b = 5, 4;
my $c := @b[0];
@b.sort;
$c = 9;
is @b[0], 9, 'the receiver keeps its element containers';
