use Test;

# A type that the body of a role's method declares belongs to the role, and is
# another one than a type of the same name in the role's body (#24528).

plan 14;

role R {
    my class A { method v { 1 } }
    method own { my class A { method v { 2 } }; A.v }
    method made { my class A { method v { 2 } }; A.new.v }
    method typed { my class A { method v { 2 } }; my A $x .= new; $x.v }
    method blocked { { my class A { method v { 2 } }; A.v } }
    method outer { A.v }
}
class C does R { }
is C.own, 2, "a method's own class";
is C.made, 2, 'an object of it';
is C.typed, 2, 'as the type of a variable';
is C.blocked, 2, 'of a block in the method';
is C.outer, 1, "the class of the role's body from another method";
is R.own, 2, 'called on the role';
is C.outer, 1, 'which is still what it was';

role Names {
    method class { my class A { }; A.^name }
    method role { my role A { }; A.^name }
    method subset { my subset S of Int; S.^name }
}
class Composer does Names { }
is Composer.class, 'Names::A', 'a class is named after the role';
is Composer.role, 'Names::A', 'a role is';
is Composer.subset, 'Names::S', 'a subset is';
module M {
    role Q { method m { my class A { }; A.^name } }
    class D does Q { }
}
is M::D.m, 'M::Q::A', 'in a module';

role Family {
    multi g(Int) { 1 }
    multi g(Str) { 2 }
    method p { &g.package.^name }
}
class Composed does Family { }
is Composed.p, 'Mu', 'the package of a multi without a proto';
multi top(Int) { 1 }
is &top.package.^name, 'Mu', 'the same in the file';
proto with-proto(|) {*}
multi with-proto(Int) { 1 }
is &with-proto.package.^name, 'GLOBAL', 'a declared proto has one';
