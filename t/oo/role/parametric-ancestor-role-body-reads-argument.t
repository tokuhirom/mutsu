use v6;
use Test;

# `role R does P[5]`: the body of `P` runs for a class that composes `R` with
# `P`'s parameter bound to 5 (#24528).

plan 13;

role P[$x] { my $n = $x; method g { $n } }
role Five does P[5] { }
role Type[::T] { my $t = T; method t { $t } }
class A does Five { }
is A.g, 5, 'a body variable of the parent role reads its argument';

role Again does Five { }
class B does Again { }
is B.g, 5, 'through two roles';

class C does P[6] { }
is C.g, 6, 'a class with another argument';
is A.g, 5, '... has a variable of its own';

role Forward[::U] does Type[U] { }
class D does Forward[Int] { }
class E does Forward[Str] { }
is D.t, Int, 'an argument that is a type parameter of the composing role';
is E.t, Str, '... in another class';

role Has[$x] { my $n = $x + 1; has $.a = $n }
role HasFive does Has[5] { }
class F does HasFive { }
is F.new.a, 6, 'an attribute default reads the body variable';

role OfInt does Type[Int] { }
class G does OfInt { }
is G.t, Int, 'a type parameter';

is (1 but Five).g, 5, 'a value the composing role is mixed into';
is Five.g, 5, 'the composing role itself';

role Also { also does P[9] }
class H does Also { }
is H.g, 9, 'also does';

role Step[$x] { my $n = $x; method step { $n++ } }
role StepFive does Step[5] { }
role StepSix does Step[6] { }
class I does StepFive { }
class J does StepSix { }
is (I.step, J.step, I.step), (5, 6, 6), 'each class counts for itself';

{
    my $x = 'outer';
    class K does Five { }
    is $x, 'outer', 'a variable of the composing scope keeps its value';
}
