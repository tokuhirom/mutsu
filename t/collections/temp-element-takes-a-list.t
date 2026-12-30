use Test;

plan 12;

# An assignment to an element is a list assignment, after `temp` and `let` too.
{
    my @a = 1, 2;
    {
        temp @a[0] = 3, 4;
        is-deeply @a, [(3, 4), 2], 'temp @a[0]';
    }
    is-deeply @a, [1, 2], '... is undone';
}
{
    my %h = a => 1;
    {
        temp %h<a> = 3, 4;
        is-deeply %h, {a => $(3, 4)}, 'temp %h<a>';
    }
    is-deeply %h, {a => 1}, '... is undone';
}
{
    my $h = {a => 1};
    {
        temp $h.<a> = 3, 4;
        is-deeply $h, ${a => $(3, 4)}, 'temp $h.<a>';
    }
    is-deeply $h, ${a => 1}, '... is undone';
}
{
    my @a = [1, 2], 3;
    {
        temp @a[0;0] = 3, 4;
        is-deeply @a[0], $[(3, 4), 2], 'temp @a[0;0]';
    }
    is-deeply @a[0], $[1, 2], '... is undone';
}
{
    my %h = a => 1;
    { let %h{"a"} = 3, 4; True }
    is-deeply %h, {a => $(3, 4)}, 'let that is kept';
    { let %h<a> = 5, 6; Nil }
    is-deeply %h, {a => $(3, 4)}, 'let that is not';
}
{
    my @a = 1, 2;
    { (temp @a[0] = 3, 4); is-deeply @a, [(3, 4), 2], 'in parentheses' }
    my $x = 1;
    { temp $x = 3; is $x, 3, 'a scalar takes one value' }
}
