use Test;

# The topic in a class body is the one around the class. The value of the
# statement before does not become it.

plan 5;

given 9 {
    class A { my $x = 3; our $seen = $_; }
    is $A::seen, 9, 'after a declaration';
}

given 9 {
    class B { my @a; @a.push(1); our $seen = $_; }
    is $B::seen, 9, 'after a method call';
}

my @each;
for 1, 2 {
    my class C { my $x; $x = $_; method m { $x } }
    @each.push: C.m;
}
is-deeply @each, [1, 2], 'in each iteration of a loop';

given 9 {
    class D { my $x = 3; class E { my $y = 4; our $seen = $_ }; our $seen = $_ }
    is-deeply ($D::seen, $D::E::seen), (9, 9), 'in a nested class';
    is $_, 9, 'and after the class';
}
