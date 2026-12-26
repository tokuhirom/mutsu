# `~~` of a Seq, a List and an Array against type objects, one at a time and
# through junctions, asked often enough for the answers to be remembered.
use Test;

plan 26;

my @seqs = (^3).map(-> $m { (^2).map({ $_ + $m }) });
my @mixed = (1, 2), [3, 4], (^2).map({ $_ });

sub all-listy(:@points where @points.all ~~ (Array:D | List:D | Seq:D)) { @points.elems }

for ^2 {
    ok  @seqs.all ~~ (Array:D | List:D | Seq:D), 'Seqs against any()';
    nok @seqs.all ~~ (Array:D | List:D), 'Seqs are no Lists';
    ok  @seqs.none ~~ (Array:D | List:D), 'none()';
    ok  @mixed.all ~~ (Array:D | List:D | Seq:D), 'mixed rows';
    nok @mixed.all ~~ Seq:D, 'not every row is a Seq';
    ok  @mixed.one ~~ Seq:D, 'exactly one is';
    ok  @mixed.any ~~ (Positional & Iterable), 'all() on the right';
    is all-listy(points => @seqs), 3, 'as a where clause';
    dies-ok { all-listy(points => [1, 2]) }, 'which refuses numbers';
}
is-deeply @seqs.map(*.List).List, ((0, 1), (1, 2), (2, 3)), 'the Seqs are still unread';

{
    my $s = (^2).map({ $_ });
    ok  $s ~~ Seq, 'a Seq in a scalar';
    nok $s ~~ List, 'is no List';
    ok  $s ~~ Sequence, 'is a Sequence' ;
    nok $s ~~ Seq:U, 'and is defined';
}
{
    role Marked { }
    my $s = (1, 2).Seq but Marked;
    ok ($s ~~ (Marked | Int)), 'a role mixed into a Seq';
    nok ((1, 2).Seq ~~ (Marked | Int)), 'a plain Seq has none';
}
{
    class Picky { method ACCEPTS($x) { $x.elems == 2 } }
    ok ((1, 2).Seq, (3, 4).Seq).all ~~ (Int | Picky.new), 'a user ACCEPTS is asked every time';
}
