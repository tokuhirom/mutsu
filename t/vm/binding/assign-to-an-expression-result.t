use Test;

plan 12;

# An assignment to the result of any expression compiles; whether it can be
# assigned is known when it runs.
{
    my @a = 1, 2;
    lives-ok { (@a>>.Int) = 3, 4 }, 'the list of a hyper method call';
    is @a, [1, 2], '... which is not the array';
    lives-ok { (@a >>+>> 1) = 3 }, 'the list of a hyper operator';
    is @a, [1, 2], '... which is not the array';
}
{
    my %h = a => 1;
    lives-ok { ({a => 1}) = b => 2 }, 'a composed hash';
    is-deeply %h, {a => 1}, '... which is not the variable';
}
{
    my @a = 1, 2;
    throws-like { ([+] @a) = 3 }, X::Assignment::RO, 'a reduction';
    throws-like { "@a[]" = 3 }, X::Assignment::RO, 'a string with interpolation';
}
{
    my $x = 1;
    throws-like { ($x++) = 3 }, X::Assignment::RO, 'a postfix operator';
    is $x, 2, '... whose operand was incremented';
    throws-like { (\($x)) = 3 }, X::Assignment::RO, 'a Capture';
    throws-like { (rx/a/) = 3 }, X::Assignment::RO, 'a Regex';
}
