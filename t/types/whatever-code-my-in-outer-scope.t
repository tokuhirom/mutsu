use v6;
use Test;

# A `my` in a starred expression (`* + (my $x = 5)`) declares its variable in
# the scope around the expression; each call of the closure assigns it.

plan 38;

{
    my $a = 3;
    my $f = * + (my $x = $a);
    nok $x.defined, 'the variable is there before the closure runs';
    is $f(2), 5, 'the closure answers';
    is $x, 3, '... and assigned the variable';
    $x = 9;
    $a = 4;
    is $f(2), 6, 'a second call runs the initializer again';
    is $x, 4, '... and assigns again';
}
{
    is-deeply (1, 2).map(* + (my $k = 5)).List, (6, 7), 'as an argument of map';
    is $k, 5, '... the variable is outside';
    is-deeply (1, 2, 3).grep(* > (my $lim = 1)).List, (2, 3), 'as an argument of grep';
    is $lim, 1, '... the variable is outside';
    my @a = 1, 2, 3;
    is @a[* - (my $n = 1)], 3, 'as an index';
    is $n, 1, '... the variable is outside';
}
{
    my $x = 1;
    {
        is (* + (my $x = 5)).(2), 7, 'a variable that shadows an outer one';
        is $x, 5, '... is the block\'s own';
    }
    is $x, 1, '... and leaves the outer one alone';
}
{
    my $f = * + (my $x);
    $x = 4;
    is $f(1), 5, 'a declaration without an initializer reads the variable';
}
{
    my $f = * + (my Int $x = 4);
    is $f(1), 5, 'a typed variable';
    is $x, 4, '... is outside';
    dies-ok { $x = 'a' }, '... with its type';
}
{
    my $f = * + (my $x is default(7));
    is $f(1), 8, 'a variable with a default';
    is $x, 7, '... is outside';
}
{
    my $f = * ~ (my @x = 1, 2);
    is $f(1), '11 2', 'an array';
    is-deeply @x, [1, 2], '... is outside';
    my $g = * ~ (my %h = a => 1);
    is $g(1), "1a\t1", 'a hash';
    is-deeply %h, { a => 1 }, '... is outside';
}
{
    my $f = * + (my ($p, $q) = 1, 2);
    is $f(1), 3, 'a list of variables';
    is "$p $q", '1 2', '... is outside';
}
{
    my $a = 3;
    my $f = * + (my $z := $a);
    is $f(1), 4, 'a bound variable';
    $a = 9;
    is $z, 9, '... is bound outside';
}
{
    my $f = * + (my $z += 4);
    $f(1);
    is $f(1), 9, 'a compound assignment adds up';
    is $z, 8, '... in the variable outside';
    my $g = * + (my Int $i .= new(4));
    is $g(1), 5, 'my Int $i .= new';
    is $i, 4, '... is outside';
}
{
    my sub twice() { my $g = * + (my $y = 5); $g(1) + $y }
    is (twice, twice), (11, 11), 'in a routine';
    my @seen;
    for ^2 { my $f = * + (my $x = $_); @seen.push: $x.defined, $f(1), $x }
    is-deeply @seen, [False, 1, 0, False, 2, 1], 'each run of a block has its own';
}
{
    my $f = (* + (my $x = 5)) * (* + (my $y = 6));
    is $f(1, 2), 48, 'one in each part of a composed closure';
    is "$x $y", '5 6', '... both are outside';
}
{
    my $f = * + (state $n = 4)++;
    is ($f(1), $f(1)), (5, 6), 'a state variable stays with the closure';
    my $g = *.map({ my $x = $_; $x + 1 });
    is-deeply $g((1, 2)).List, (2, 3), 'a block in the expression keeps its variables';
}
