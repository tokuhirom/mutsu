use Test;

# `.^isa(T)` and `.^does(T)`, each asked more than once at a call site of its
# own: a repeated question is answered from the first answer.
role R { }
role Q[::T] { }
class A { }
class P is A does R { }
class C does Q[Int] { }
class I is Int { }
class L is Array { }
subset Big of Int where * > 10;

sub asks($text, $want, &ask) { is (ask() for ^3).map(*.raku).join(' '), $want, $text }

{ my $o = P.new; asks 'isa of a parent', '1 1 1', { $o.^isa(A) } }
{ my $o = P.new; asks 'isa of its class', '1 1 1', { $o.^isa(P) } }
{ my $o = A.new; asks 'isa of a subclass', '0 0 0', { $o.^isa(P) } }
{ my $o = P.new; asks 'isa of a role', '0 0 0', { $o.^isa(R) } }
{ asks 'isa on a type object', '1 1 1', { P.^isa(A) } }
{ my $o = P.new; asks 'does of a role', 'Bool::True Bool::True Bool::True', { $o.^does(R) } }
{ my $o = A.new; asks 'does of a role it has not', 'Bool::False Bool::False Bool::False', { $o.^does(R) } }
{ asks 'does on a type object', 'Bool::True Bool::True Bool::True', { P.^does(R) } }
{ my $o = C.new; asks 'does of a parametric role', 'Bool::True Bool::True Bool::True', { $o.^does(Q[Int]) } }
{ my $o = C.new; asks 'and of another one', 'Bool::False Bool::False Bool::False', { $o.^does(Q[Str]) } }
{ my $o = I.new(3); asks 'isa of a built-in parent', '1 1 1', { $o.^isa(Int) } }
{ my $o = L.new(3); asks 'isa Array', '1 1 1', { $o.^isa(Array) } }
{ my $o = L.new(3); asks 'does Positional', 'Bool::True Bool::True Bool::True', { $o.^does(Positional) } }

# One site, several types.
{
    sub ask($o, $t) { $o.^isa($t) }
    is (ask(P.new, A), ask(A.new, P), ask(P.new, A), ask(P, Int), ask(I.new(1), Int)).join(' '), '1 0 1 0 1', 'one site, several types';
}

# Methods named `isa` and `does` are not the metaobject's.
class Own { method isa($) { 'own isa' }; method does($) { 'own does' } }
{ my $o = Own.new; asks 'an own isa is not asked', '0 0 0', { $o.^isa(A) } }
{ my $o = Own.new; is ($o.isa(A) for ^2).join(','), 'own isa,own isa', 'but .isa asks it' }

# A user-declared `^isa`.
class Meta { method ^isa(\t, $x) { "meta" } }
{ my $o = Meta.new; is ($o.^isa(A) for ^3).join(','), 'meta,meta,meta', 'a method ^isa' }

# The answer changes with the class.
{
    my \Late = Metamodel::ClassHOW.new_type(name => 'Late');
    role LR { }
    sub does-it(Mu $o) { $o.^does(LR) }
    sub isa-it(Mu $o)  { $o.^isa(A) }
    is (does-it(Late), does-it(Late)), (False, False), 'before the role is added';
    is (isa-it(Late), isa-it(Late)), (0, 0), 'before the parent is added';
    Late.^add_role(LR);
    Late.^add_parent(A);
    Late.^compose;
    is isa-it(Late.new), 1, 'after the parent is added';
    is does-it(Late.new), True, 'after the role is added';
}

# A role mixed into one object.
{
    sub does-it($o) { $o.^does(R) }
    my $o = A.new;
    is (does-it($o), does-it($o)), (False, False), 'an object without the role';
    is does-it($o but R), True, 'the same object with it';
    is does-it($o), False, 'and without it again';
}

# A role mixed into the metaobject.
{
    class Mixed { }
    sub isa-it($o) { $o.^isa(A) }
    my $o = Mixed.new;
    is (isa-it($o), isa-it($o)), (0, 0), 'the built-in metaobject';
    Mixed.HOW does role { method isa(|) { 'how' } };
    is isa-it($o), 'how', 'a role mixed into the metaobject answers';
}

done-testing;
