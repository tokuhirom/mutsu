use Test;

# `my $x is default(EXPR)` without an initializer runs EXPR once (#23939).

plan 8;

my (@untyped, @typed, @state, @expression);
my $x is default(do { @untyped.push(1); 7 });
is $x, 7, 'the value';
$x = 1;
$x = Nil;
is $x, 7, 'the value after Nil';

my Int $y is default(do { @typed.push(1); 8 });
is $y, 8, 'the value of a typed variable';

state $s is default(do { @state.push(1); 9 });
is $s, 9, 'the value of a state variable';

is (my $e is default(do { @expression.push(1); 10 })), 10, 'the value of a declaration in an expression';

is (@untyped, @typed, @state, @expression)>>.elems.max, 1, 'each argument ran once';

my $z is default(constant X = 1);
is $z + X, 2, 'a declaration in the argument';

my ($p, $q) is default(3);
is-deeply ($p, $q), (3, 3), 'a group';
