use Test;

# `our $x` makes a container in the package's stash and binds a lexical `$x` to
# it. A later `:=` binds the lexical alone: the stash keeps its container
# (#26062). A `BEGIN` in a class that reads the variable changes nothing.

plan 15;

our $a1 = 1;
my $q1 = 5;
$a1 := $q1;
is-deeply ($a1, $OUR::a1, OUR::<$a1>, $GLOBAL::a1), (5, 1, 1, 1), 'the stash keeps the container';
$OUR::a1 = 9;
is-deeply ($a1, $q1, $OUR::a1, OUR::<$a1>), (5, 5, 9, 9), 'a store through OUR:: goes to it';
$GLOBAL::a1 = 2;
is-deeply ($a1, $q1, $OUR::a1), (5, 5, 2), 'and one through GLOBAL::';
$OUR::a1++;
is-deeply ($q1, $OUR::a1), (5, 3), 'and an increment';

our $a2 = 1;
sub rebinds { my $q = 5; $a2 := $q }
rebinds();
is-deeply ($a2, $OUR::a2), (5, 1), 'a routine rebinds the lexical';

our $a3 = 1;
my $q3 = 5;
$OUR::a3 := $q3;
is-deeply ($a3, $OUR::a3, OUR::<$a3>, $GLOBAL::a3), (1, 5, 5, 5), 'a `:=` of $OUR::x binds in the stash';

our $b1 = 1;
is OUR::<$b1>, 1, 'ahead of a class with a BEGIN';
class B1 { BEGIN { $b1 } }
is-deeply (OUR::<$b1>, GLOBAL::<$b1>, $GLOBAL::b1, $OUR::b1), (1, 1, 1, 1), 'and behind it';
$OUR::b1 = 9;
is $b1, 9, 'the variable and the stash have one container';

our $b2;
class B2 { BEGIN { $b2 = 7 } }
is OUR::<$b2>, 7, 'a value that the BEGIN stored';
$OUR::b2 = 9;
is $b2, 9, '... is in the one container';

our $b3 = 1;
sub changes { class B3 { BEGIN { $b3 } }; $b3 = 4 }
changes();
is-deeply (OUR::<$b3>, $GLOBAL::b3), (4, 4), 'the class is in a routine';

our $b4 = 1;
{
    my $b4 = 2;
    class B4 { BEGIN { $b4 } }
    is $b4, 2, 'the BEGIN reads a `my` of an inner block';
}
is-deeply ($OUR::b4, $b4), (1, 1), 'which is not the one in the stash';

our $b5 = 1;
class B5 { BEGIN { $b5 } }
my $q5 = 5;
$b5 := $q5;
is-deeply ($b5, $OUR::b5), (5, 1), 'rebound behind such a class';
