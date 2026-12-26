use Test;

# `[op=] $a, $b` applies an assigning operator to variables. `[=]` groups to
# the right, `[+=]` to the left.

plan 13;

{
    my ($a, $b, $c) = 1, 2, 3;
    [+=] $a, $b, $c;
    is-deeply ($a, $b, $c), (6, 2, 3), '[+=] adds everything to the first variable';
}
{
    my ($a, $b) = 5, 2;
    is ([-=] $a, $b), 3, '[-=] yields the assigned value';
    is $a, 3, '[-=] writes the first variable';
}
{
    my ($a, $b) = 5, 2;
    [min=] $a, $b;
    is $a, 2, '[min=] works with a word operator';
}
{
    my ($a, $b) = 'x', 'y';
    [~=] $a, $b;
    is $a, 'xy', '[~=] concatenates';
}
{
    my ($a, $b) = 5, 2;
    [R-=] $a, $b;
    is-deeply ($a, $b), (5, -3), '[R-=] writes the last variable';
}
{
    my ($a, $b, $c) = 1, 2, 3;
    [=] $a, $b, $c;
    is-deeply ($a, $b, $c), (3, 3, 3), '[=] assigns from the right';
}
{
    my @a = 1, 2;
    [+=] @a[0], @a[1];
    is-deeply @a, [3, 2], '[+=] writes an element';
}
{
    my ($a, $b) = 1, 2;
    [(|)=] $a, $b;
    is-deeply $a, set(1, 2), 'a set operator';
}

throws-like { EVAL '[+=] 1, 2' }, Exception, 'a literal cannot be assigned to',
    message => /'immutable' .* 'Int'/;
throws-like { EVAL 'my $a = 1; 3 += $a' }, Exception, '3 += $a names the value',
    message => /'immutable Int (3)'/;

for '[,=]', '[or=]' -> $op {
    throws-like { EVAL "my (\$a, \$b); $op \$a, \$b" }, Exception,
        "$op is refused", message => /'Cannot reduce'/;
}
