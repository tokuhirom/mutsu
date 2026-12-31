use Test;

# `R[]` names the role `R` without arguments, also where it is the type of a
# variable, a parameter, an attribute or a return value (#25600).

plan 21;

role R { }
class C does R { }

my R[] $v = C.new;
is $v.^name, 'C', 'a variable takes an object that does the role';
is $v.VAR.of.^name, 'R', 'the type is the role';
throws-like { $v = 5 }, X::TypeCheck::Assignment, 'and refuses another one';
my R[] $u;
is $u.^name, 'R', 'the initial value';
my R[] @a = C.new;
is @a.^name, 'Array[R]', 'the elements of an array';
my R[ ] $w;
is $w.^name, 'R', 'a blank in the brackets';

multi f(R[] $) { 'role' }
multi f($) { 'any' }
is f(C.new), 'role', 'a parameter';
is f(1), 'any', '... that does not take another object';
is (sub (R[] $x) { }).signature.raku, ':(R $x)', 'the signature';

sub r(--> R[]) { C.new }
is r().^name, 'C', 'a return type';
is &r.returns.^name, 'R', '... is the role';

sub s() returns R[] { C.new }
is s().^name, 'C', '... of a returns trait';

class H { has R[] $.a }
is H.new(a => C.new).a.^name, 'C', 'an attribute';

role N[$n = 3] { method n { $n } }
my N[] $n = 5 but N;
is $n.n, 3, 'a role whose parameter has a default';

my Positional[] $p = (1, 2);
is $p.elems, 2, 'a built-in role';
my Associative[] $h = {};
is $h.^name, 'Hash', 'another one';

my Array[R[]] $n1 .= new;
$n1.push(C.new);
is $n1.elems, 1, 'the brackets inside of other arguments';
sub g(Array[R[]] $x) { $x.elems }
is g(Array[R].new(C.new)), 1, '... of a parameter';
my %h{R[]};
%h{C.new} = 1;
is %h.elems, 1, 'the keys of a hash';

throws-like 'my Int[] $x', X::NotParametric, 'a type that takes no arguments';
throws-like 'class K { }; my K[] $x', X::NotParametric, 'a class';
