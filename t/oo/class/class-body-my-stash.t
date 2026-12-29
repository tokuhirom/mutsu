use Test;

# `MY::<$x>` in the body of a class, role or grammar names the body's own
# variables (#25457).
plan 15;

class Reads {
    my $e = "M";
    my @a = 1, 2;
    my %h = a => 1;
    is MY::<$e>, "M", 'a scalar of the class body';
    is-deeply MY::<@a>, [1, 2], 'an array';
    is-deeply MY::<%h>, { a => 1 }, 'a hash';
    { nok MY::<$e>.defined, 'a nested block has no such variable'; }
    method m { MY::<$e> }
    method own { my $e = 3; MY::<$e> }
}
nok Reads.m.defined, 'nor has a method';
is Reads.own, 3, 'a method has its own';

grammar G { my $e = "M"; is MY::<$e>, "M", 'a grammar' }
our $in-role;
role R { my $e = 5; $in-role = MY::<$e>; }
class C does R { }

is $in-role, 5, 'a role';

class Writes {
    my $e = 1;
    MY::<$e> = 4;
    is $e, 4, 'an assignment reaches the variable';
    MY::<$e>++;
    is $e, 5, '`++` too';
    my @a = 1;
    MY::<@a> = 3, 4;
    is-deeply @a, [3, 4], 'and a list assignment';
    MY::<$e> := 9;
    is $e, 9, 'and a binding';
}

my $e = 1;
class Hides { my $e = 2; is MY::<$e>, 2, 'the body hides an outer variable' }
class Outer {
    class Inner { my $e = 7; is MY::<$e>, 7, 'a nested class' }
    my $e = 5;
    is MY::<$e>, 5, 'and the class around it';
}
