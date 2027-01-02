use Test;

# The type parameters a role's methods see are those of the composition the
# method came from, whichever class calls it and in whichever order.

plan 20;

role R[::T, ::U = Str] {
    method mk(T $x, U $y = U) { T.^name ~ U.^name ~ $x.gist }
    method k(\x) { my &c = -> T $z { T.^name ~ $z }; c(x) }
}
class A does R[Int] { }
class B does R[Str, Int] { }
class C is A { }
role M[::T] { multi method mk(T $x) { T.^name ~ $x.gist } }
class D does M[Int] does M[Rat] { }
role Q[::T] does R[T, T] { method q(T $v) { self.mk($v, $v) ~ T.^name } }
class E does Q[Num] { }
class F { }

for ^2 {
    is A.mk(1), 'IntStr1', 'a composition with a defaulted parameter';
    is B.mk('a'), 'StrInta', 'another composition of the same role';
    is C.mk(2), 'IntStr2', 'a subclass sees its parent\'s composition';
    is A.k(3) ~ B.k('z') ~ C.k(4), 'Int3StrzInt4', 'a closure in the method sees them';
    is D.mk(1), 'Int1', 'one role composed twice: the first candidate';
    is D.mk(1.5), 'Rat1.5', 'one role composed twice: the second candidate';
    is E.q(1e0), 'NumNum1Num', 'a role that passes its parameter on';
    is (F but R[Int]).mk(9), 'IntStr9', 'a mixin';
    is R[Str].mk('p'), 'StrStrp', 'a punned role';
    dies-ok { A.mk('no') }, 'the parameter type is checked';
}
