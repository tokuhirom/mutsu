use Test;

plan 5;

# A class whose compound name puts it under a package it is not declared
# inside is outside that package's body: the package's lexical constants
# are not in scope in its methods (#22972).

module M { our constant DateTime = 5; }
class M::Q { method who { DateTime.^name } }
is M::Q.new.who, 'DateTime', 'a package constant does not shadow a core type in a later M::Q';

module N { my constant Shadow = 6; }
class N::R { method probe { (try EVAL 'Shadow') // 'not seen' } }
is N::R.probe, 'not seen', 'a package my constant is not in scope in a later N::R';

# A class declared inside the body still sees the body's lexicals.
module P {
    my constant C = 3;
    my $x = 4;
    class Q { method c { C } }
    class A::B { method x { $x }; method c { C } }
}
is P::Q.c, 3, 'a class declared in the body sees its constant';
is P::A::B.x, 4, 'a compound-named class declared in the body sees its my variable';
is P::A::B.c, 3, 'a compound-named class declared in the body sees its constant';
