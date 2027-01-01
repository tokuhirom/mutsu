use Test;

plan 12;

# The short name of a type declared in a class body ends with the body, and
# only such names do (#25836).

class Inner { method m { 'outside' } }
class InnerMost { method m { 'outside most' } }

class Outer {
    my class Inner { method m { 'inside' } }
    our class Shared { method m { 'shared' } }
    method inner { Inner.m }
    method most { InnerMost.m }
}

is Inner.m, 'outside', 'the outer class is back after the body';
is Outer.inner, 'inside', 'a method sees the nested one';
is Outer.most, 'outside most', 'a name that only starts like it is left alone';
is Outer::Shared.m, 'shared', 'an our class by its full name';
nok ::('Shared') ~~ Outer::Shared, '... but not by its short one';

class OuterMost {
    my class Inner { method m { 'inside most' } }
    method inner { Inner.m }
}
is OuterMost.inner, 'inside most', 'a class whose name starts like another';
is Outer.inner, 'inside', '... does not disturb that one';
is Inner.m, 'outside', '... nor the outer class';

class Outer::Deep {
    class Inner { method m { 'deep' } }
    method inner { Inner.m }
}
is Outer::Deep.inner, 'deep', 'a class with a qualified name';
is Outer::Deep::Inner.m, 'deep', '... its nested class by the full name';
is Inner.m, 'outside', '... and the outer class afterwards';

{
    my role Part { method m { 'part' } }
    class Whole { my role Part { method m { 'own part' } }; method p { Part.new.m } }
    is Part.new.m ~ ',' ~ Whole.p, 'part,own part', 'a nested role';
}
