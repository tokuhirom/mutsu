use Test;

# Stores through a bound name, an `is rw` routine's answer, and the assignment
# forms of an infix that is a routine (#23611). Expected values are rakudo's.

plan 24;

{
    my @a = 1, 2;
    my $t := @a;
    $t += 3;
    is-deeply @a, [5], '`$t += 3` stores into the Array $t is bound to';
    dies-ok { $t = 3 }, 'a plain assignment to the name is refused';
}
{
    my @a = 1, 2, 3;
    my $t := @a;
    is-deeply ($t ~= 3), ['1 2 33'], 'the value of `~=` is the Array';
    is-deeply @a, ['1 2 33'], 'which holds the result';
}
{
    my @a = 1, 2, 3;
    my $t := @a;
    $t .= map(* + 1);
    is-deeply @a, [2, 3, 4], '`.=` reads the Array before it is refilled';
}
{
    my %h = a => 1;
    my $t := %h;
    $t &&= (:2b);
    is-deeply %h, {:2b}, '`&&=` on a bound Hash';
}
{
    my @a = 1, 2;
    my $t := @a;
    sub f { $t += 3 }
    f;
    is-deeply @a, [5], 'from a routine that closes over the name';
}
{
    my @a = 1, 2;
    my $x = @a;
    my $t := $x;
    $t += 1;
    is-deeply @a, [1, 2], 'a name bound to a Scalar assigns the Scalar';
    is $x, 3, 'which then holds the sum';
}

class O {
    my %x;
    my @y = 1, 2;
    method h is rw { %x }
    method y is rw { @y }
    method five is rw { 5 }
}
{
    my $o = O.new;
    $o.h<a> = 4;
    is-deeply $o.h, {:4a}, 'an element of the Hash an `is rw` method answers';
    $o.h = (:3k);
    is-deeply $o.h, {:3k}, 'and the Hash itself';
    $o.y[1] = 9;
    is-deeply $o.y, [1, 9], 'an element of the Array it answers';
    $o.y = 3, 4;
    is-deeply $o.y, [3, 4], 'and the Array itself';
    throws-like { $o.five = 4 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Int (5)',
        'an answer without a container is named';
}

{
    my $v;
    my $p = Pair.new("a", $v = 3);
    $p.value += 2;
    is $v, 5, 'Pair.new takes the container of an assignment argument';
}

{
    my @a = 1, 2;
    my %h = a => 2;
    my $x = 2;
    sub element(&op) { @a[0] [&op]= 5 }
    is element(&[+]), 6, '`[&op]=` on an element, &op a parameter';
    is-deeply @a, [6, 2], 'stores the result';
    sub key(&op) { %h<a> [&op]= 3; 1 }
    key(&[*]);
    is-deeply %h, {:6a}, 'on a Hash element';
    sub scalar(&op) { $x [&op]= 3; 1 }
    scalar(&[-]);
    is $x, -1, 'on a scalar';
}
{
    my @a = 1, 2;
    sub hyper(&op) { @a >>[&op]=>> 3; 1 }
    hyper(&[*]);
    is-deeply @a, [3, 6], '`>>[&op]=>>` on an Array';
    my ($x, $y) = 1, 2;
    sub targets(&op) { ($x, $y) >>[&op]=>> 3; 1 }
    targets(&[*]);
    is-deeply ($x, $y), (3, 6), 'on a list of variables';
    my @b = 1, 2, 3;
    sub slice(&op) { @b[0, 1] >>[&op]=>> 3; 1 }
    slice(&[*]);
    is-deeply @b, [3, 6, 3], 'on a slice';
}
{
    my @a = 1, 2;
    my $t := @a;
    $t += 3 for ^2;
    is-deeply @a, [4], 'the store counts the refilled Array the next time';
    @a.push: 7;
    is-deeply $t, [4, 7], 'and the name still stands for it';
}
