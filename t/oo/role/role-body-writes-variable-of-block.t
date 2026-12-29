use Test;

# The body of a role runs when a class composes it, at BEGIN time for a class
# of a package, and writes the variables of the block around it (#25492).

plan 21;

{
    my @g;
    my $seen;
    role R1 { @g.push: 1; $seen = @g.elems }
    class A1 does R1 { }
    is $seen, 1, 'the body sees its own write';
    is @g, '1', 'an array';
}
{
    my %h;
    role R2 { %h<a> = 1 }
    class A2 does R2 { }
    is-deeply %h, %(a => 1), 'a hash';
}
{
    my $s;
    role R3 { $s = 4 }
    class A3 does R3 { }
    is $s, 4, 'a scalar';
    $s++;
    is $s, 5, 'which is an ordinary variable afterwards';
}
{
    my @g = 5;
    role R4 { @g.push: 1 }
    class A4 does R4 { }
    is @g, '5', 'the initializer runs later';
}
{
    my Int @g;
    role R5 { @g.push: 1 }
    class A5 does R5 { }
    is @g, '1', 'a typed array';
    is @g.of, Int, 'of the same type';
}
{
    my @g;
    role R6[$t] { @g.push: $t }
    class A6 does R6[3] { }
    class B6 does R6[4] { }
    is @g, '3 4', 'two classes and a role parameter';
}
{
    my @g;
    role Q7 { @g.push: 7 }
    role R7 does Q7 { @g.push: 1 }
    class A7 { also does R7 }
    is @g, '1 7', 'a role that composes another, in the body of the class';
}
{
    my @g;
    {
        my @g;
        role R8 { @g.push: 1 }
        class A8 does R8 { }
        is @g, '1', 'the nearest variable of the name';
    }
    is @g, '', 'and not one further out';
}
{
    my @g;
    role R9 { @g.push: 1; method m { @g.push: 2; @g } }
    class A9 does R9 { }
    is A9.m, '1 2', 'a method uses the same array';
    is @g, '1 2', 'as the block does';
}
{
    my @g;
    package P11 { role R11 { @g.push: 1 }; class A11 does R11 { } }
    is @g, '1', 'in a package';
}
{
    my @g;
    role R12 { @g.push: 1 }
    package P12 { class A12 does R12 { } }
    is @g, '1', 'a class in a package';
}
{
    my @g;
    package P13 { my @g; role R13 { @g.push: 1 }; class A13 does R13 { } }
    is @g, '', 'a variable of the package is another one';
}
{
    my @g;
    role R14 { @g.push: 1 }
    if 0 { class A14 does R14 { } }
    is @g, '1', 'a class in a block that does not run';
}

for 1, 2 {
    my @g;
    role R15 { @g.push: 1 }
    class A15 does R15 { }
    is @g, '1', "pass $_ of a loop";
}

sub f { my $s; role R16 { $s = 1 }; class A16 does R16 { }; $s++ }
is (f, f), '1 1', 'each call starts from the value the body left';
