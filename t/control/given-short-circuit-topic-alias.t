use Test;

# `//`, `||`, `&&`, their word forms and `?? !!` return the operand they
# chose, container and all: a given/with/for over the result aliases the
# chosen variable, and is a read-only value when a non-variable won
# (#20102). Every answer is rakudo's; checked against it.

plan 15;

my $a = 1; given $a // 2 { $_ = 5 }
is $a, 5, 'given over // writes the chosen variable';

my $b = 1; with $b // 2 { $_ = 5 }
is $b, 5, 'with over // writes the chosen variable';

my $c = 1; for $c // 2 { $_ = 5 }
is $c, 5, 'for over // writes the chosen variable';

my $d; given $d // (my $e = 3) { $_ = 9 }
ok !$d.defined, 'the undefined left operand is untouched';
is $e, 9, 'a declaration chosen on the right is aliased';

my $f = 0; my $g = 4; given $f || $g { $_ = 7 }
is "$f $g", '0 7', '|| aliases the right operand it chose';

my $h = 1; my $i = 2; given $h && $i { $_ = 8 }
is "$h $i", '1 8', '&& aliases the right operand it chose';

my $k = 1; given $k ?? $k !! 0 { $_ = 6 }
is $k, 6, 'a ternary aliases the branch it chose';

throws-like { my $j; given $j // 2 { $_ = 5 } }, X::AdHoc,
    'given over a chosen literal is read-only';
throws-like { my $j; with $j // 2 { $_ = 5 } }, X::AdHoc,
    'with over a chosen literal is read-only';
throws-like { my $j; for $j // 3 { $_ = 5 } }, X::AdHoc,
    'for over a chosen literal is read-only';

my $m = [1, 2]; my $n = 0; for $m // 9 { $n++ }
is $n, 1, 'for over a chosen item variable iterates it once';

my $p = 0; my $q = 1; with $p || $q { $_ = 4 }
is "$p $q", '0 4', 'with over || writes the chosen variable';

my $calls = 0;
sub f { $calls++; 0 }
my $u = 1; given f() || $u { $_ = 6 }
is $u, 6, 'a call operand still lets the variable be aliased';
is $calls, 1, 'and runs once';
