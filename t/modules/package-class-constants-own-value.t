use Test;

plan 4;

# Each class of one package keeps its own `constant` of a shared name.
package P {
    class A { constant type = 'a'; method type { type } }
    class B { constant type = 'b'; method type { type } }
    class C {
        constant type = 'c';
        has $.native;
        submethod BUILD() { $!native = type }
        method type { type }
    }
}

is P::A.type, 'a', 'first class';
is P::B.type, 'b', 'second class reads its own constant';
is P::C.type, 'c', 'last class';
is P::C.new.native, 'c', 'a BUILD reads its own constant';
