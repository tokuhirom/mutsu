use Test;

# #20151 (after #20128): a `$` parameter typed with a user class, role or
# subset binds the value itself unless the type relates to Iterable, as
# rakudo's binder decides from the nominal type. A subset answers for its
# refinee. Checked against rakudo.

plan 13;

class C {}
role R {}
subset S of Int;
subset SA of Any;
class D does Iterable { method iterator { (1,).iterator } }
class E is Array {}
class Outer::Inner {}

is (sub (C $a) { $a.VAR.^name })(C.new), 'C', 'a user class parameter holds the value';
is (sub (R $a) { $a.VAR.^name })(C.new but R), 'C+{R}', 'a user role parameter';
is (sub (S $a) { $a.VAR.^name })(3), 'Int', 'a subset of Int answers for Int';
is (sub (Outer::Inner $a) { $a.VAR.^name })(Outer::Inner.new), 'Outer::Inner',
    'a qualified class name';
class M { method m(C $x) { $x.VAR.^name } }
is M.m(C.new), 'C', '... in a method';
multi mm(C $a) { $a.VAR.^name }
is mm(C.new), 'C', '... in a multi candidate';
is (C.new, C.new).map(-> C $x { $x.VAR.^name }).List, <C C>, '... in a pointy block';

is (sub (SA $a) { $a.VAR.^name })(3), 'Scalar', 'a subset of Any keeps its Scalar';
is (sub (D $a) { $a.VAR.^name })(D.new), 'Scalar', 'a class that does Iterable keeps its Scalar';
is (sub (D $a) { my @x = $a; @x.elems })(D.new), 1, '... and is one item in a list';
is (sub (E $a) { my @x = $a; @x.elems })(E.new(1, 2, 3)), 1, 'an Array subclass stays one item';

sub assign(C $a) { $a = C.new }
throws-like { assign(C.new) }, Exception, message => 'Cannot assign to an immutable value',
    'assigning to it is an immutable-value error';
sub same(C $x) { my $y := $x; $x =:= $y }
ok same(C.new), 'a binding of it is the same value';
