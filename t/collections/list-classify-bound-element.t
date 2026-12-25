use Test;

# A mapper element that something was bound to is read like any other (#23720).

plan 10;

my @m = <a b>, <c d>;
my $r := @m[0];
is-deeply (0, 1).classify(@m)<a><b>, [0], 'classify, an array';
is-deeply (0, 1).classify(@m)<c><d>, [1], 'and its other element';
is (0, 1).categorize(@m).keys.sort.join('|'), 'a|b|c|d', 'categorize, an array';
{
    my %h;
    %h.classify-list(@m, 0, 1);
    is-deeply %h<a><b>, [0], 'classify-list';
    my %c;
    %c.categorize-list(@m, 0, 1);
    is %c.keys.sort.join('|'), 'a|b|c|d', 'categorize-list';
}
{
    my %m = 0 => <a b>, 1 => <c d>;
    my $r := %m<0>;
    is (0, 1).categorize(%m).keys.sort.join('|'), 'a|b|c|d', 'a hash';
    .Str for %m.values;
    is-deeply (0, 1).classify(%m)<c><d>, [1], 'a hash whose values were read in a loop';
}
{
    my @p = (<a b>, <c d>), (<e f>,);
    my $r := @p[0];
    is-deeply (0, 1).categorize(@p)<c><d>, [0], 'a list of paths';
}
{
    my @k = 'x', 'y';
    my $r := @k[0];
    is (0, 1).classify(@k).keys.sort.join('|'), 'x|y', 'a plain key';
    my $b = BagHash.new;
    my @n = 'x', <x z>;
    my $s := @n[1];
    $b.categorize-list(@n, 0, 1);
    is-deeply $b, <x x z>.BagHash, 'onto a BagHash';
}
