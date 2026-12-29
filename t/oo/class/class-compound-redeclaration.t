use Test;

plan 11;

throws-like 'class O::P {}; module M { class O::P {} }',
    X::Redeclaration, symbol => 'O::P', 'the outer implicit package owns P';
throws-like 'module A { class B {} }; class C { class A::B {} }',
    X::Redeclaration, symbol => 'A::B', 'an explicit module has the same effect';
throws-like 'module D { class E::F {}; module G { class E::F {} } }',
    X::Redeclaration, symbol => 'E::F', 'an enclosing module supplies the head';
throws-like 'class H::I::J {}; module K { class H::I::J {} }',
    X::Redeclaration, symbol => 'H::I::J', 'the diagnostic keeps every component';
throws-like 'class L::M {}; module N { class L::Q {} }; class L::Q {}',
    X::Redeclaration, symbol => 'L::Q', 'a new member goes into the visible package';
lives-ok { EVAL 'class R::S {}; module T { class R {}; class R::S {} }' },
    'a nearer class shadows the head';
lives-ok { EVAL 'class U::V {}; module W { package U {}; class U::V {} }' },
    'a nearer package shadows the head';
lives-ok { EVAL 'class Foo::Bar {}; module Baz { my class Foo::Bar {} }' },
    'a lexical declaration does not install a package member';
lives-ok { EVAL 'module One { class Xx::Yy {} }; module Two { class Xx::Yy {} }' },
    'siblings can create independent heads';
lives-ok { EVAL 'module Early { class Later::Child {} }; class Later::Child {}' },
    'a later head is not visible yet';
lives-ok { EVAL 'class Part {}; module Container { class Part {} }' },
    'unqualified names stay local to the package';
