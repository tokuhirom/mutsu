use Test;

# A closure made in a `Str.AST` unit's parse-time `BEGIN` writes a scalar of
# the scope that called `.AST`, during the run and after it, as a direct
# assignment in the `BEGIN` does (#20960). Checked against rakudo.

plan 5;

my $z;
Q|BEGIN { my $c = { $z = 7 }; $c() }; 1|.AST;
is $z, 7, 'a closure called in the BEGIN writes the caller scalar';

my $w;
my $k;
Q|BEGIN { $k = { $w = 8 } }; 1|.AST;
$k();
is $w, 8, 'a closure the BEGIN leaves writes it when called later';

my $y;
Q|BEGIN { $y = 6 }; 1|.AST;
is $y, 6, 'a direct assignment still writes it';

my $n = 1;
Q|BEGIN { -> { $n++ }(); -> { $n++ }() }; 1|.AST;
is $n, 3, 'two closures share the one variable';

my $v;
EVAL Q|BEGIN { my $c = { $v = 7 }; $c() }; 1|;
is $v, 7, 'as a string EVAL does';
