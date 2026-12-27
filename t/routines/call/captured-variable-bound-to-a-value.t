use Test;

# A sub that captures a variable bound to a value (`my $z := [1]`) sees a
# read-only variable, and binding another name to it binds the value (#25103).

plan 9;

{
    my $z := [1, 2];
    sub store { $z = 3 }
    dies-ok { store }, 'an array';
}
{
    my $z := 1..3;
    sub store { $z = 3 }
    dies-ok { store }, 'a range';
}
{
    my $z := { a => 1 };
    sub store { $z = 3 }
    dies-ok { store }, 'a hash';
}
{
    my $z := [1];
    my $kept;
    sub keep   { $kept := $z }
    sub rebind { $z := [] }
    keep;
    rebind;
    is $kept.elems, 1, 'a name bound in one sub keeps the value another sub replaces';
    is $z.elems, 0, 'the variable has the new one';
}
{
    my @a = 1, 2;
    my $t := @a;
    sub add { $t += 3 }
    add;
    is-deeply @a, [5], '+= stores into the array the variable is bound to';
}
sub parameter($x) {
    sub store { $x = 3 }
    store;
}
dies-ok { parameter(my $a = 5) }, 'a parameter';
{
    my $w = 1;
    sub write { $w = 2 }
    sub hides($w) { write }
    hides(5);
    is $w, 2, 'a writable variable, called where a parameter of that name is';
}
{
    my $z := my $container = 5;
    sub store { $z = 3 }
    store;
    is $container, 3, 'a variable bound to a container';
}
