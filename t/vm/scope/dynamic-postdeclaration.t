use Test;

# https://github.com/tokuhirom/mutsu/issues/23397
# A dynamic variable cannot be declared in a scope that already used the name:
# the use looked it up in the callers.

plan 25;

sub refused($code, $symbol, $what) {
    throws-like $code, X::Dynamic::Postdeclaration, :$symbol, $what;
}

refused '$*t = 5; my $*t = 7', '$*t', 'an assignment';
refused 'my $x = $*t; my $*t = 7', '$*t', 'a read';
refused '"$*t"; my $*t = 7', '$*t', 'inside a string';
refused '$*t++ for ^2; my $*t = 7', '$*t', 'in a modified statement';
refused '1 if $*t; my $*t = 7', '$*t', 'in a statement modifier';
refused 'if $*t { }; my $*t = 7', '$*t', 'in a condition';
refused '$*t; our $*t = 7', '$*t', 'an our declaration';
refused '$*t; my ($*t, $z) = 1, 2', '$*t', 'a list declaration';
refused '@*t.push(1); my @*t = 7', '@*t', 'an array';
refused '%*t<a> = 1; my %*t', '%*t', 'a hash';
refused '&*t; my &*t = { ; }', '&*t', 'a routine';
refused 'my $*t = 1; { $*t = 5; my $*t = 7 }', '$*t', 'in a nested block';
refused 'sub f { $*t; my $*t = 3 }', '$*t', 'in a routine that is not called';
refused 'my class A { method m { $*t; my $*t = 3 } }', '$*t', 'in a method';
refused '$*OUT; my $*OUT = 1', '$*OUT', 'a variable of the setting';

is EVAL('my $*t = $*t // 3; $*t'), 3, 'the initializer may use the outer one';
is EVAL('if 1 { $*t = 5 if 0 }; my $*t = 7; $*t'), 7, 'a use in a nested block';
is EVAL('my $y = { $*t }; my $*t = 7; $y()'), 7, 'a use in a closure';
is EVAL('my $a = "{ 1 || $*t }"; my $*t = 3; $*t'), 3, 'a use in an interpolated block';
is EVAL('do { 1 || $*t }; my $*t = 3; $*t'), 3, 'a use in a do block';
is EVAL('1 || $*t; { my $*t = 7; $*t }'), 7, 'a declaration in a nested block';
is EVAL('CALLERS::<$*t>; my $*t = 3; $*t'), 3, 'the spelling the message suggests';
is EVAL('(my $*t) = 3; $*t'), 3, 'a declaration in parentheses';
is EVAL('sub f(:$*t) { $*t }; f(:t(3))'), 3, 'a dynamic parameter';
is EVAL('state $*u = 3; $*u'), 3, 'a state variable';
