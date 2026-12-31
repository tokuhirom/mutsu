use v6;
use Test;

# `(my $x is default(3) = 1, 2)`: the declaration is worth the container.

plan 16;

{
    my $l := (my $ is default(3) = 1, 3);
    is ~$l, '1 3', 'the value is the initializer, not the default';
    $l[0] = 9;
    is ~$l, '9 3', 'the element is writable';
    $l[0] = Nil;
    is ~$l, '3 3', 'Nil restores the default';
}
{
    my $l := (my $n is default(3) = 1, 3);
    $l[0] = 9;
    is $n, 9, 'the element is the variable';
}
{
    my $c = \(my $ is default(3) = 1, 3);
    $c[0] = 9;
    is $c[0], 9, 'in a Capture';
}
{
    my $p = Pair.new('a', my $ is default(3) = 1);
    $p.value = 9;
    is $p.value, 9, 'in Pair.new';
}
{
    my @seen;
    for (my $ is default(3) = 1), my $ is default(4) = 2 { $_++; @seen.push($_) }
    is ~@seen, '2 3', 'in the list of a for';
}
{
    my $l := (my $ is default(3), 3);
    is $l[0], 3, 'without an initializer';
    $l[0] = 9;
    is $l[0], 9, 'and writable';
}
{
    my $l := (my Int $ is default(3) = 1, 3);
    throws-like { $l[0] = 'a' }, X::TypeCheck::Assignment, 'the type holds';
}
{
    (my $n is default(3) = 1);
    is $n, 1, 'a parenthesized declaration';
    my $x = (my $ is default(3) = 1);
    is $x, 1, 'assigned to another variable';
}
{
    (my $n is default(3)) += 1;
    is $n, 4, 'a compound assignment starts from the default';
}
{
    my $s = '';
    for ^2 { (my $n is default(3)) .= succ; $s ~= $n }
    is $s, '44', 'a fresh variable on each pass';
}
sub f { (my $n is default(3) = 1); { $n++ }(); $n }
is (f, f), (2, 2), 'captured by a block';
is (my $z is default(3) = 1).VAR.name, '$z', 'its name';
