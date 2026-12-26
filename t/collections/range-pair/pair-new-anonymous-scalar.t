use Test;

plan 6;

# `Pair.new('k', my $ = 1)` keeps the container of the anonymous scalar (#24603).

{
    my $p = Pair.new('k', my $ = 1);
    is $p.value.VAR.^name, 'Scalar', 'the value is a container';
    $p.value = 4;
    is $p.raku, ':k(4)', '... that can be written';
}
{
    my $p = Pair.new('k', (my $ = 1));
    $p.value++;
    is $p.value, 2, 'a declaration in parentheses';
}
{
    my @p = (^3).map: { Pair.new($_, my $ = $_) };
    .value++ for @p;
    is @p.map(*.value).join(','), '1,2,3', 'a container of its own in each call';
}
is Pair.new('k', my $ = (1, 2)).raku, ':k($(1, 2))', 'a list in it is an item';
is (k => my $ = (1, 2)).raku, ':k($(1, 2))', '... and in the literal';
