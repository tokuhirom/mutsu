use Test;

# A typed variable that a Pair or a List holds refuses a wrong value there.

plan 13;

{
    my Int $x = 3;
    my $p = Pair.new('k', $x);
    throws-like { $p.value = 'a' }, X::TypeCheck::Assignment, 'Pair.new of a variable';
    $p.value = 4;
    is $x, 4, 'whose container the Pair holds';
}
{
    my $p = Pair.new('k', my Int $y);
    throws-like { $p.value = 'a' }, X::TypeCheck::Assignment, 'of a declaration';
    $p.value = 5;
    is $y, 5, 'which is written as well';
}
{
    my $p = Pair.new('k', my Int $ = 2);
    throws-like { $p.value = 'a' }, X::TypeCheck::Assignment, 'of an anonymous one';
    is $p.value, 2, 'which keeps its value';
}
{
    my Int $x = 3;
    my $l := List.new($x, 1);
    throws-like { $l[0] = 'a' }, X::TypeCheck::Assignment, 'an element of List.new';
    $l[0] = 6;
    is $x, 6, 'is the variable';
}
{
    my $x is default(7) = 1;
    my $p = Pair.new('k', $x);
    $p.value = Nil;
    is $p.value, 7, 'a default is kept, too';
}

# Parentheses around the variable change nothing.
{
    my $x = 1;
    my $p = Pair.new('k', ($x));
    $p.value++;
    is $x, 2, 'Pair.new and a variable in parentheses';
    my $l = List.new(($x), 5);
    $l[0]++;
    is $x, 3, 'List.new';
    my $c = \(($x));
    $c[0]++;
    is $x, 4, 'a Capture';
}
{
    my $p = Pair.new('k', (my $n = 1));
    $p.value = 7;
    is $n, 7, 'a declaration in parentheses';
}
