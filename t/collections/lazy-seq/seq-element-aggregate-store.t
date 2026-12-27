use Test;

# An Array, a Hash or a List that is an element of a Seq takes a list
# assignment.
plan 10;

{
    my @v = 6, 5;
    my @w = 8, 7;
    my $q = (@v, @w).reverse;
    $q[0] = 1, 2;
    is-deeply @w, [1, 2], 'an Array in a stored Seq';
    $q[1] = 3;
    is-deeply @v, [3], 'one value';
    (@v, 1).Seq[0] = 4, 5;
    is-deeply @v, [4, 5], 'an Array in a Seq that is not stored';
}
{
    my %h = a => 1;
    my $q = (%h, 1).Seq;
    $q[0] = (b => 2);
    is-deeply %h, { b => 2 }, 'a Hash';
}
{
    my ($a, $b) = 1, 2;
    my $q = (($a, $b), 1).Seq;
    $q[0] = 7, 8;
    is "$a $b", '7 8', 'a List hands its items to the containers it holds';
}
{
    my $x = 1;
    my $q = ($x, 2).Seq;
    $q[0] = 7, 8;
    is-deeply $x, (7, 8), 'a scalar in a Seq takes a list whole';
    throws-like { $q[1] = 3 }, X::Assignment::RO, 'a value is refused';
    throws-like { $q[1] = (3, 4) }, X::Assignment::RO, 'also with a list';
}
{
    my @v = 6, 5;
    my $l = (@v, 1);
    throws-like { $l[0] = 0 }, X::Assignment::RO, 'a List refuses the store, as in Rakudo';
    is-deeply @v, [6, 5], 'and changes nothing';
}
