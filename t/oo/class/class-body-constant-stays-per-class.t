use Test;

# A class body's sigil-less `constant` is lexical to that body. Several
# classes in one package block declaring the same constant name each keep
# their own value; a later body must not overwrite an earlier one's (#21956).

plan 7;

package P {
    class A { constant kk = "a"; method t { kk } }
    class R { constant kk = "r"; method t { kk } }
    class F { constant kk = "f"; method t { kk } }
}

is P::A.t, 'a', 'first class reads its own constant';
is P::R.t, 'r', 'middle class reads its own constant, not the last one';
is P::F.t, 'f', 'last class reads its own constant';
is P::R::kk, 'r', 'the our-scoped constant is in the class package';

package Q {
    class A { my constant kk = "a" }
    class R { my constant kk = "r"; method t { kk } }
    class F { my constant kk = "f" }
}

is Q::R.t, 'r', 'a `my constant` stays per class too';

package S {
    class A { constant kk = "a" }
    class B { constant kk = "b" }
    class R { constant kk = "r"; has $.v = kk; method t { kk } }
    class F { constant kk = "f" }
}

is S::R.new.v, 'r', 'an attribute default reads the class constant';
is S::R.t, 'r', 'with more than one earlier class';
