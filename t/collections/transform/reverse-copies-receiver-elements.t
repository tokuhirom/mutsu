use Test;

# `.reverse` on an Array returns a new Seq; the receiver keeps its order and
# its element containers (#21155: the reverse works on a copy of the
# elements, not on the receiver's element vector).

plan 5;

my @a = 1, 2, 3;
is-deeply @a.reverse.List, (3, 2, 1), 'reverse of an Array';
is-deeply @a, [1, 2, 3], 'the receiver keeps its order';
my @s = 1, 2;
@s.shift;
@s.push(5);
is-deeply @s.reverse.List, (5, 2), 'reverse after a shift reads only the live elements';

my @b = 5, 4;
my $c := @b[0];
@b.reverse;
$c = 9;
is @b[0], 9, 'the receiver keeps its element containers';
is-deeply (1, Nil).reverse.List, (Nil, 1), 'a List keeps its Nil';
