use Test;

# An `our sub` of a class in a routine, a closure or a loop means the types of
# the class body, also when the file declares one of the name (#25995).

plan 7;

sub f { class S { my role C { method w { "s" } }; our sub one { (1 but C).w } }; S::one }
is f, "s", 'a role, in a class of a routine';
is f, "s", '... called again';

sub g { class T { my class C { method w { "t" } }; our sub one { C.w } }; T::one }
is g, "t", 'a class';

sub h { class U { my role C { }; our sub one { C.^name } }; U::one }
is h, "U::C", 'the name of the type';

sub p { class V { my role P[$x] { method w { "v$x" } }; our sub one { (1 but P[3]).w } }; V::one }
is p, "v3", 'a parametric role';

my $c = { class W { my role C { method w { "w" } }; our sub one { (1 but C).w } }; W::one };
is $c(), "w", 'in a closure';

for 1 {
    class X { my role C { method w { "x" } }; our sub one { (1 but C).w } };
    is X::one, "x", 'in a loop';
}

my role C { method w { "file" } }
my role P[$x] { method w { "file$x" } }
