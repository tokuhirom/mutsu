use Test;

# `our $x` and `our constant x` of one package are two names (#24254).

plan 17;

module M { our $e = 3; our constant e = 5; our sub sum { $e + e } }
is $M::e, 3, 'the variable of a module';
is M::e, 5, 'the constant of a module';
is M::e + $M::e, 8, 'both in one expression';
is M::sum(), 8, 'both in a sub of the module';
is-deeply M::.keys.sort.List, ('$e', '&sum', 'e'), 'both are members of the package';
is M::<e>, 5, 'the constant as a member';
is M::<$e>, 3, 'the variable as a member';
is ::('M::e'), 5, 'the constant by a symbolic name';

module Assigned { our $q = 3; our constant q = 5 }
$Assigned::q = 9;
is "$Assigned::q {Assigned::q}", '9 5', 'an assignment changes the variable alone';

module First { our constant q = 5; our $q = 3 }
is "$First::q {First::q}", '3 5', 'the constant declared first';

class C { our $q = 3; our constant q = 5; method both { "$q {q}" } }
is C.both, '3 5', 'in a method of a class';
is "$C::q {C::q}", '3 5', 'of a class, from outside';

module E { our $shared = 3; our constant shared is export = 5 }
import E;
is shared, 5, 'an exported constant';

module T { sub O { 3 }; class O { method m { 4 } } }
is T::O.m, 4, 'a class beside a lexical sub of its name';

module Core { constant e is export = 5; constant pi is export = 6 }
{
    import Core;
    is e, 5, 'an imported constant ahead of a core term';
    is (sub { pi })(), 6, 'in a routine too';
}
is e.Int, 2, 'the core term outside the block of the import';
