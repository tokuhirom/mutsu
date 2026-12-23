use Test;

# A declaration with an initializer inside an argument list or a list is one
# term: the comma after it separates arguments, not chained declarations.

plan 20;

sub c(|c) { c.raku }
class A { method m(|c) { c.raku } }

is c(my $p = 1, my $q = 2), '\(1, 2)', 'two declarations are two arguments';
is c(3, my $p1 = 1, my $q1 = 2, my $r1 = 3), '\(3, 1, 2, 3)', 'after another argument';
is c(my Int $m = 1, my Str $n = "x"), '\(1, "x")', 'typed declarations';
is A.m(my $cc = 1, my $dd = 2), '\(1, 2)', 'method arguments';
is A.m(my $ = 1, my $ = 2), '\(1, 2)', 'anonymous variables of a method call';
is c((my $ = 1), (my $ = 2)), '\(1, 2)', 'parenthesized anonymous variables';

sub f($a is rw, $b is rw) { $a++; $b += 10; "$a $b" }
is f(my $u = 1, my $v = 2), '2 12', 'each binds an `is rw` parameter';
is "$u $v", '2 12', '... and writes its variable';

is (my $h = 1, my $i = 2).raku, '(1, 2)', 'in a list';
is [my $j = 1, my $k = 2].raku, '[1, 2]', 'in an array composer';

my $a = 1, my $b = 2, my $d = 3;
is "$a $b $d", '1 2 3', 'chained declarations of a statement';
my $o = 5, my $w = 6 if True;
is $w, 6, 'a chain with a statement modifier';

sub value($x) { $x }
is value(my Int $n1 is default(42)), 42, 'a typed declaration with a default';
is value((my Int $n2 is default(43))), 43, '... in parentheses';
is value(my Int $n3 is default(44) = Nil), 44, '... and an explicit Nil';
sub nothing { Nil }
is value(my Int $n4 is default(45) = nothing()), 45, "... and a computed Nil";
$n4 = Nil;
is $n4, 45, "... which a later Nil restores";

# An anonymous variable's value is one item, itemized once.
sub k(*@x) { @x.raku }
is k(my $ = [1, 2]), '[[1, 2],]', 'slurpy argument from an anonymous variable';
my &code = -> *@x { @x.raku };
is code(my $ = (1, 2)), '[(1, 2),]', '... of a code variable';
is A.m(my $ = (1, 2)), '\($(1, 2))', '... of a method, which keeps the container';
