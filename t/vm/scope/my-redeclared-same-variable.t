use Test;

# Two `my $x` in one scope are one variable (#23529).

plan 11;

{
    my $x = 6;
    my &f = { $x };
    my $x = 7;
    is f(), 7, 'a closure made between the declarations sees the second value';
    is $x, 7, 'and so does the scope';
}
{
    my $x = 6;
    my $y := $x;
    my $x = 7;
    is $y, 7, 'a name bound to the variable';
}
{
    my @a = 1, 2;
    my &f = -> { @a };
    my @a = 3, 4;
    is-deeply f(), [3, 4], 'an array';
}
{
    my %h = a => 1;
    my &f = -> { %h };
    my %h = b => 2;
    is-deeply f(), { b => 2 }, 'a hash';
}
{
    my $x = 1;
    my &f = { $x };
    my $x;
    is f(), 1, 'a second declaration without a value leaves it';
}
{
    my @seen;
    for 1, 2 {
        my $x = 6;
        my &f = { $x };
        my $x = 7 + $_;
        @seen.push: &f;
    }
    is-deeply @seen.map({ .() }).List, (8, 9), 'each iteration has its own variable';
}
{
    my $x = 6;
    {
        my $x = 7;
        is $x, 7, 'a my of an inner block hides the outer one';
    }
    is $x, 6, 'and leaves it alone';
}
{
    my $x = 1;
    my $x = 'b';
    is $x, 'b', 'the second value may be of another type';
    $x = 'any';
    is $x, 'any', 'the variable takes any value';
}
