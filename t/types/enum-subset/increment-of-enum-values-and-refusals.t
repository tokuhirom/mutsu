use v6;
use Test;

# `++` and `--` step from what the variable holds: an enum value counts as its
# number, and a value that has no `.succ` is refused instead of becoming 1.

plan 31;

enum E <a b c>;
enum Tens (ten => 10, twenty => 20);
enum Word (one => "x", two => "y");
enum Half (half => 1.5e0);

{ my $x = c; is $x++, c, 'postfix ++ answers the enum value'; is $x, 3, 'and steps its number'; }
{ my $x = c; $x--; is $x, 1, 'postfix --'; }
{ my $x = c; is ++$x, 3, 'prefix ++'; is --$x, 2, 'and the plain number steps on'; }
{ my $x = c; $x++ for ^3; is $x, 5, 'in a loop'; }
{ my $x = twenty; $x++; is $x, 21, 'an enum with explicit values'; isa-ok $x, Int; nok $x ~~ Tens, 'no longer the enum'; }
{ my $x = More; $x++; is $x, 2, 'a built-in enum'; }
{ my $x = half; $x++; is-deeply $x, 2.5e0, 'a Num enum'; }
{ my $x = one; $x++; is-deeply $x, two, 'a string enum steps to its next value'; $x--; is-deeply $x, one, 'and back'; }
{ my @a = c, a; @a[0]++; is @a[0], 3, 'an array element'; }
{ my %h = z => c; %h<z>--; is %h<z>, 1, 'a hash element'; }
{ my class A { has $.x is rw = c }; my $o = A.new; $o.x++; is $o.x, 3, 'an attribute'; }
{ my sub f($p is copy) { $p++; $p }; is f(c), 3, 'an `is copy` parameter'; }
{ my $x = c; my $y := $x; $y++; is $x, 3, 'through a binding'; }
{ my $x = c but "z"; $x++; is $x, 3, 'an enum value with a role'; }
{ my $x = 5 but role { method succ { 9 } }; $x++; is $x, 6, 'an Int steps as an Int whatever a role says'; }

{ my $x = v1.2;      throws-like { $x++ }, X::Method::NotFound, 'a Version', method => 'succ'; }
{ my $x = 1..3;      throws-like { $x++ }, X::Method::NotFound, 'a Range', method => 'succ'; is-deeply $x, 1..3, 'which stays'; }
{ my $x = set(1);    throws-like { $x-- }, X::Method::NotFound, 'a Set', method => 'pred'; }
{ my $x = /a/;       throws-like { ++$x }, X::Method::NotFound, 'a Regex', method => 'succ'; }
{ my @a = set(1),;   throws-like { @a[0]++ }, X::Method::NotFound, 'an element', method => 'succ'; }

{ my Rat $x;     throws-like { $x++ }, X::TypeCheck::Assignment, 'an undefined Rat does not take the Int 1'; }
{ my Complex $x; throws-like { $x-- }, X::TypeCheck::Assignment, 'nor does a Complex'; }
{ my Num $x;     $x++; is-deeply $x, 1e0, 'an undefined Num has its own step'; }
{ my Bool $x;    $x++; is-deeply $x, True, 'and so has a Bool'; }
{ my Rat $x = 1.5; $x++; is-deeply $x, 2.5, 'a defined Rat steps'; }
