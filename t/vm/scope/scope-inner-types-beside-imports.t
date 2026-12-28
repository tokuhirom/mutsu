use Test;
use lib 't/lib';
use InnerTypesBesideImports;

# A type or constant that an inner scope declares hides the imported one of its
# name there, and only there (#25204).

{
    class Dir { method z { 5 } }
    is Dir.z, 5, 'a class over an imported enum';
    is Dir.new.z, 5, 'an instance of it';
    ok Dir.new ~~ Dir, 'it matches the class';
    is EVAL('Dir.z'), 5, 'an EVAL means the class';
    is EVAL('sub f { Dir.z }; f'), 5, 'so does a routine of the EVAL';
    sub g { Dir.z }
    is g, 5, 'a routine of the block';
    is (-> { Dir.z })(), 5, 'a closure of the block';
}
is Dir.enums.elems, 4, 'behind the block the name means the enum again';

{
    class Shape { method z { 5 } }
    my Shape $x .= new;
    sub f(Shape $s) { $s.z }
    is f($x), 5, 'a class over an imported role, as a parameter type';
    ok $x ~~ Shape, 'a match against the class';
}
{
    my class Shape { method z { 6 } }
    my Shape $x .= new;
    sub f(Shape $s) { $s.z }
    is f($x), 6, 'a lexical class as a parameter type';
    ok $x ~~ Shape, 'a match against the lexical class';
}
dies-ok { EVAL 'class C does Shape { }' }, 'behind the blocks the name means the role';

{
    enum Way <P Q>;
    is P.^name, 'Way', 'an enum over an imported enum';
    is Way.enums.keys.sort.join(' '), 'P Q', 'its keys';
    sub f(Way $d) { $d.key }
    is f(P), 'P', 'a parameter of the type';
}
{
    subset Pos of Int where * < 0;
    sub f(Pos $x) { $x }
    is f(-1), -1, 'a subset over an imported one, as a parameter type';
    my Pos $x = -5;
    is $x, -5, 'as the type of a variable';
    ok -1 ~~ Pos, 'a match against it';
    nok 1 ~~ Pos, 'a value of the imported subset does not match';
}
ok 1 ~~ Pos, 'behind the block the name means the imported subset';

{
    grammar Axis { token TOP { a } }
    is Axis.parse('a').Str, 'a', 'a grammar over an imported enum';
}
{
    my class Dir { class In { method z { 7 } } }
    is Dir::In.z, 7, 'a class nested in a lexical one';
}
{
    class LIMIT { method z { 3 } }
    is LIMIT.z, 3, 'a class over an imported constant';
}
is LIMIT, 42, 'behind the block the constant is back';

module A {
    class Dir { method z { 7 } }
    our sub m { Dir.z }
    class Shape { method z { 8 } }
    our sub s { my Shape $x .= new; sub f(Shape $s) { $s.z }; f($x) }
    constant LIMIT = 3;
    our sub l { LIMIT }
}
is A::m, 7, 'a class of a module over an imported enum';
is A::s, 8, 'a class of a module over an imported role';
is A::l, 3, 'a constant of a module over an imported one';

class B {
    class Shape { method z { 9 } }
    method g { my Shape $x .= new; $x.z }
    method h { sub f(Shape $s) { $s.z }; f(Shape.new) }
}
is B.g, 9, 'a class nested in a class, as the type of a variable';
is B.h, 9, 'as a parameter type';

# The same with sigilless names of the program.
my \OUTER-TERM = 42;
module C {
    constant OUTER-TERM = 3;
    our sub n { OUTER-TERM }
    our sub closure { my $x = -> { OUTER-TERM }; $x() }
    module D { our sub n { OUTER-TERM } }
}
is C::n, 3, 'a constant of a module over an outer term';
is C::closure, 3, 'read by a closure';
is C::D::n, 3, 'read in a nested module';
module Our {
    our \OUTER-TERM = 4;
    our sub n { OUTER-TERM }
}
is Our::n, 4, 'an our term of a module over an outer term';
class F {
    our \OUTER-TERM = 5;
    method m { OUTER-TERM }
}
is F.m, 5, 'an our term of a class over an outer term';
constant CONST = 42;
module G {
    constant CONST = (3, 3).pick;
    our sub n { CONST }
}
is G::n, 3, 'a constant computed at BEGIN time over an outer constant';
my \HIDDEN = 42;
{
    my class HIDDEN { method z { 6 } }
    is EVAL('HIDDEN.z'), 6, 'an EVAL means the class that hides a term';
    {
        my \HIDDEN = 7;
        is EVAL('HIDDEN'), 7, 'and a nearer term that hides the class';
    }
}
is EVAL('HIDDEN'), 42, 'behind the block the term is back';

done-testing;
