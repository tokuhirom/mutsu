use Test;

# A native scalar holds no type object: storing `Nil` or a type object into an
# already-declared `int`/`num`/`str` variable fails the unbox, as in rakudo,
# instead of decaying to the native zero (#21396).

plan 11;

my int $x = 1;
throws-like { $x = Nil }, Exception, message => 'Cannot unbox a type object (Nil) to int.',
    'Nil into an int';
is $x, 1, '... and the int keeps its value';

my num $n = 1e0;
throws-like { $n = Nil }, Exception, message => 'Cannot unbox a type object (Nil) to a num.',
    'Nil into a num';
my str $s = 'a';
throws-like { $s = Nil }, Exception, message => 'Cannot unbox a type object (Nil) to a str.',
    'Nil into a str';
my int8 $b = 1;
throws-like { $b = Nil }, Exception, message => 'Cannot unbox a type object (Nil) to int.',
    'Nil into an int8';
my uint $u = 1;
throws-like { $u = Nil }, Exception,
    message => 'Cannot unbox a type object (Nil) to an unsigned int.',
    'Nil into a uint';

sub f { my int $y = 2; $y = Nil; $y }
throws-like { f() }, Exception, message => 'Cannot unbox a type object (Nil) to int.',
    'a routine local int';

my int $z = 1;
throws-like { $z = Int }, Exception, message => 'Cannot unbox a type object (Int) to int.',
    'a type object into an int';
my str $t = 'a';
throws-like { $t = Str }, Exception, message => 'Cannot unbox a type object (Str) to a str.',
    'a type object into a str';

my int $d;
is $d, 0, 'a declaration with no initializer still defaults to 0';
my int $v = 5;
$v = 3;
is $v, 3, 'an ordinary store still works';
