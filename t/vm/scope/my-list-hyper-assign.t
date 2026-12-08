use Test;

# A hyper assignment right after a list declaration assigns the declared
# variables (`my ($a, $b) >>=<< ...`, #20551).

plan 5;

my ($a, $b) >>=<< (1, 2);
is "$a $b", '1 2', '>>=<< to a my list';

my ($p, $q) »=« (3, 4);
is "$p $q", '3 4', 'the Unicode spelling';

my ($c, %h, $d) >>=<< (1, {x => 2}, 3);
is "$c {%h<x>} $d", '1 2 3', 'a hash among the declared variables (BlkMeV)';

my $tuple = (4, 5);
my ($x, $y) >>=<< $tuple;
is $x + $y, 9, 'from a variable holding the list';

my ($m, $n) = 6, 7;
is $m + $n, 13, 'an ordinary list assignment is unchanged';
