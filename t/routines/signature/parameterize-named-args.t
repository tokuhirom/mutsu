use Test;

# .^parameterize passes named arguments to a role's named parameters,
# as R[:n(1)] does (#21608).

plan 5;

my role C[*%rest] { method r { %rest.raku } }

my $o = [] but C.^parameterize(:x(1));
is $o.r, '{:x(1)}', 'slurpy named role parameter gets a .^parameterize named arg';

my $p = [] but C[:y(2)];
is $p.r, '{:y(2)}', 'R[:n(v)] still binds the slurpy named parameter';

my role D[$a, *%n] { method r { "$a {%n.raku}" } }
my $q = [] but D.^parameterize(1, :z(3));
is $q.r, '1 {:z(3)}', 'positional and named args both reach the role';

my role E[:$n] { method n { $n } }
my $e = [] but E.^parameterize(:n(7));
is $e.n, 7, 'a named role parameter gets a .^parameterize named arg';

class K does C[:w(4)] { }
is K.new.r, '{:w(4)}', 'class does R[:n(v)]';
