use Test;

# A block that ends another block and declares a variable of a name the outer
# scope has: the declaration ends with the block, whatever the blocks after it
# declare.

plan 18;

{
    my $s = 3;
    given 5 { { my $s = 1; } }
    { my $s = 4; $s = 7 }
    is $s, 3, 'in `given`';
}
{
    my $s = 3;
    with 5 { my $n = 1; { my $s = 1; } }
    if 1 { my $s = 4; }
    is $s, 3, 'in `with`, then an `if` with its own';
}
{
    my $s = 3;
    given 5 { when 5 { { my $s = 1; } } }
    given 6 { my $s = 4; }
    is $s, 3, 'in `when`';
}
{
    my $s = 3;
    given 5 { default { { { my $s = 1; } } } }
    { my $s; }
    is $s, 3, 'two levels in `default`';
}
{
    my $s = 3;
    my $r = do { { my $s = 1; $s + 1 } };
    { my $s = 4; }
    is $r, 2, '`do` answers the value of the block';
    is $s, 3, 'in `do`';
}
{
    my $s = 3;
    my $r = do if 1 { { my $s = 1; $s } };
    { my $s = 4; }
    is $r, 1, '`do if` answers the value of the block';
    is $s, 3, 'in `do if`';
}
{
    my @s = 3;
    given 5 { { my @s = 1, 2; } }
    { my @s = 4; }
    is-deeply @s, [3], 'an Array';
    my %h = a => 1;
    given 5 { { my %h = b => 2; } }
    { my %h; }
    is-deeply %h, {a => 1}, 'a Hash';
    my &c = { 3 };
    given 5 { { my &c = { 1 }; } }
    { my &c = { 5 }; }
    is c(), 3, 'a routine variable';
}
{
    my $s = 3;
    given 5 { { my $s = 1; } }
    is EVAL('$s'), 3, 'EVAL sees the outer variable';
    my &f = { $s };
    { my $s = 4 }
    is f(), 3, 'and so does a closure';
}
{
    my $s = 3;
    sub f { given 5 { { my $s = 1; return $s } }; 9 }
    is f(), 1, '`return` out of the block';
    for ^3 { given $_ { { my $s = 1; next if $_ == 1; last if $_ == 2 } } }
    { my $s = 4 }
    is $s, 3, '`next` and `last` out of the block';
    try { given 5 { { my $s = 1; die 'x' } } }
    { my $s = 4 }
    is $s, 3, '`die` out of the block';
}
{
    my $s = 3;
    given 5 { { my $x = 1; $s = 8 } }
    { my $s = 4 }
    is $s, 8, 'a write to the outer variable stays';
    given 5 { { my $t := $s; $t = 9 } }
    { my $s = 4 }
    is $s, 9, 'also through a bound name';
}
