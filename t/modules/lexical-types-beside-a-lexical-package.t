use Test;

# `my class P::I` beside a `my package P` is declared under that spelling. It is
# no member of the package's own storage, and a sub reads it as such.

plan 6;

my package P { our sub q { 3 } }
my class P::I { method z { 4 } }
my enum P::E <a b>;
my subset P::S of Int;
my role P::R { method r { 5 } }
my class P::Q::J { }

sub class-of-p { P::I.z ~ P::I.^name }
is class-of-p(), '4P::I', 'a class';
sub routine-of-p { P::q() }
is routine-of-p(), 3, 'a routine of the package itself';
sub key-of-p { P::E::a.raku }
is key-of-p(), 'P::E::a', 'a key of an enum';
sub subset-of-p { (3 ~~ P::S) ~ ('x' ~~ P::S) }
is subset-of-p(), 'TrueFalse', 'a subset';
sub role-of-p { my class C does P::R { }; C.r }
is role-of-p(), 5, 'a role';
sub deeper-in-p { P::Q::J.^name }
is deeper-in-p(), 'P::Q::J', 'a class two parts down';
