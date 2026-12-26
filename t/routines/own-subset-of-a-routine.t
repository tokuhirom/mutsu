use Test;

# A type that a routine or a block declares hides one of the same name further
# out, whatever kind of type each of the two is (#24664).

plan 11;

my subset S of Str;
my class C { }

sub subset-over-subset { my subset S of Int; (3 ~~ S, 'a' ~~ S) }
is subset-over-subset(), (True, False), 'a subset over a subset';
sub enum-over-subset { my enum S <a b>; (a ~~ S, 'a' ~~ S) }
is enum-over-subset(), (True, False), 'an enum over a subset';
sub class-over-subset { my class S { }; (S.new ~~ S, 'a' ~~ S) }
is class-over-subset(), (True, False), 'a class over a subset';
sub enum-over-class { my enum C <c d>; (d ~~ C, 'a' ~~ C) }
is enum-over-class(), (True, False), 'an enum over a class';

sub as-a-value { my subset S of Int; my $type = S; 3 ~~ $type }
ok as-a-value(), 'the type as a value';
sub from-a-sub { my subset S of Int; sub inner { 3 ~~ S }; inner() }
ok from-a-sub(), 'in a sub of the routine';
sub in-when { my subset S of Int; given 3 { when S { 'matched' }; default { 'no' } } }
is in-when(), 'matched', 'in a `when`';

{
    my enum S <e f>;
    sub of-a-block { f ~~ S }
    ok of-a-block(), 'an enum of a block, from a sub in it';
}
{
    my enum C <g h>;
    sub over-a-class { h ~~ C }
    ok over-a-class(), 'the same over a class';
}

ok 'a' ~~ S, 'the subset of the file is what it was';
ok C.new ~~ C, 'and the class';
