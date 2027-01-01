use Test;

# A `.map` block whose value is a variable around it answers the variable's
# container on every call.

plan 12;

my @a = 1, 2, 3;
for 1..2 -> $round {
    my $w = 5;
    my \r = @a.map({ $w }).eager;
    is-deeply r.List, (5, 5, 5), "the value, round $round";
    $w = 8;
    is-deeply r.List, (8, 8, 8), 'the results follow the variable';
    $_ = 7 for @a.map({ $w });
    is $w, 7, 'and write it';
}
{
    my Int $w = 5;
    my \r = @a.map({ $w }).eager;
    $w = 8;
    is-deeply r.List, (8, 8, 8), 'a typed variable';
}
{
    my @w = 1, 2;
    my $w := @w[1];
    $_ = 7 for @a.map({ $w });
    is-deeply @w, [1, 7], 'a variable bound to an element';
}
{
    my $w = 5;
    my \r = @a.map(-> $v { $w }).eager;
    $w = 8;
    is-deeply r.List, (8, 8, 8), 'a pointy block';
}
{
    sub f($w) { @a.map({ $w }).eager }
    is-deeply f(4).List, (4, 4, 4), 'a read-only parameter';
}
{
    my $w = 5;
    is-deeply @a.map({ last if $_ == 3; $w }).eager.List, (5, 5), 'last';
}
is-deeply @a.map({ my $k = $_ + 1; $k }).eager.List, (2, 3, 4), 'a variable of the block';
