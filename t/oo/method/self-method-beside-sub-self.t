use Test;

# `self` is a term of the grammar: a routine of the name is called with
# parentheses only (#25796). Every expectation is what Rakudo answers.

plan 15;

{
    my class B {
        sub self() { 99 }
        has $.a is rw = 3;
        has $.made = self.^name;
        method q { 7 }
        method name { self.^name }
        method object { self }
        method returned { return self }
        method nested { my sub f { self }; f().^name }
        method listed { (self, 1).map(*.^name).join(',') }
        method argument { taken(self) }
        sub taken($x) { $x.^name }
        method interpolated { "{self.q} $.q {self.returned.q}" }
        method stores { self.a = 5; $!a }
        method called { self() }
    }
    is B.new.name, 'B', 'a method call on self';
    is B.new.object.^name, 'B', 'self alone';
    is B.new.returned.^name, 'B', 'a returned self';
    is B.new.nested, 'B', 'self in a sub of the method';
    is B.new.listed, 'B,Int', 'self in a list';
    is B.new.argument, 'B', 'self as an argument';
    is B.new.interpolated, '7 7 7', 'self in a string';
    is B.new.stores, 5, 'an assignment through self';
    is B.new.made, 'B', 'self in an initializer';
    is B.new.called, 99, 'self() calls the sub';
}
{
    sub self($x) { $x + 1 }
    my class C { method m { self.^name }; method n { self(1) } }
    is C.new.m, 'C', 'a sub outside of the class';
    is C.new.n, 2, '... is called with an argument';
}
{
    my &self = { 99 };
    my class D { method m { self.^name } }
    is D.new.m, 'D', 'a code variable of the name';
}
{
    my role R { sub self { 99 }; method m { self.^name } }
    my class E does R { }
    is E.new.m, 'E', 'a sub in a role';
}
throws-like 'sub self() { 99 }; self', X::Syntax::Self::WithoutObject, 'outside of a class there is no self';
