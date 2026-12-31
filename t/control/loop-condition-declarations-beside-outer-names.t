use Test;

# A `my` in a loop's condition belongs to the scope around the loop. When that
# is the body of another loop, its exit gives an outer variable of the name back.

plan 17;

my $x = 77;
my Str $s = 'o';
my @a = 1, 2;

for ^2 {
    my $j = 0;
    while (my $x = $j++) < 3 { }
    is $x, 3, 'the variable is seen after its loop';
}
is $x, 77, 'the outer one is untouched';
is EVAL(q[$x]), 77, 'also by name';

for ^2 { my $j = 0; loop (my $s = 0; $s < 3; $s++) { } }
is EVAL(q[$s]), 'o', 'a C-style loop';
lives-ok { $s = 'k' }, 'the outer variable keeps its own type';
throws-like { $s = 5 }, X::TypeCheck::Assignment, 'and checks it';

for ^2 { my $j = 0; while (my @a = 1 xx $j++) < 3 { } }
is EVAL(q[@a]), [1, 2], 'an array';

for ^2 { my $j = 0; repeat { } while (my $x = $j++) < 3 }
is EVAL(q[$x]), 77, 'repeat while';

for ^2 { my $j = 0; until (my $x = $j++) > 3 { } }
is EVAL(q[$x]), 77, 'until';

if 1 { my $j = 0; while (my $x = $j++) < 3 { } }
is EVAL(q[$x]), 77, 'inside an if';

sub f { for ^2 { my $j = 0; while (my $x = $j++) < 3 { my $z = $x } }; EVAL q[$x] }
is (f() for ^3), (77, 77, 77), 'in a sub';

my \t = 9;
for ^2 { my $j = 0; while (my \t = $j++) < 3 { } }
is EVAL(q[t]), 9, 'a sigilless name';

for ^2 {
    my $n = 0;
    while (do { my $sum = 0; for ^3 { my $x = $_; $sum += $x }; $sum + $n }) < 5 { $n++ }
}
is EVAL(q[$x]), 77, 'a loop inside a condition';

for ^2 { while (my $w = 5) < 3 { } }
nok (try EVAL q[$w]), 'nothing is left where there was no outer one';

my @c;
for ^3 -> $i { while (my $v = $i) < 0 { }; @c.push({ $v }) }
is @c.map({ .() }), (0, 1, 2), 'each iteration of the outer loop has its own';

{ while (my $x = 1) < 0 { }; is $x, 1, 'in a plain block' }
