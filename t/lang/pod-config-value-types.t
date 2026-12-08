use Test;

plan 8;

=begin pod
=for pod :feist<1 2 3 4> :name<x> :one<42>
=end pod

=begin table :k1(2.3) :k2[-2.3] :k3[+1e4] :k4(-3.1E-04)
foo
=end table

my $c = $=pod[0].contents[0].config;
is-deeply $c<feist>, <1 2 3 4>, ':key<a b> is a List of allomorphs';
is-deeply $c<name>, 'x', ':key<word> is a Str';
isa-ok $c<one>, IntStr, ':key<42> is an IntStr';

my $t = $=pod[1].config;
isa-ok $t<k1>, Rat, ':k(2.3) is a Rat';
isa-ok $t<k2>, Rat, ':k[-2.3] is a Rat';
is $t<k2>, -2.3, 'negative decimal keeps its sign';
isa-ok $t<k3>, Num, 'an exponent makes a Num';
is $t<k4>, -3.1E-04, 'negative exponent value';
