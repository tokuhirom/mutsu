use v6;
use lib $?FILE.IO.parent(3).add('lib');
use Test;

# A `::`-qualified parameter type that names nothing is rejected at compile
# time, as a bare unknown name is (#20015); a qualified name that does name a
# type is accepted.

plan 10;

throws-like q[sub f(Foo::Nope $x) { }], X::Parameter::InvalidType,
    'an unknown qualified type is rejected';
throws-like q[class Foo { }; sub f(Foo::Nope $x) { }], X::Parameter::InvalidType,
    'also under a declared package';
throws-like q[use QualifiedParamTypeModule; sub f(QualifiedParamTypeModule::Nope $x) { }],
    X::Parameter::InvalidType, 'also under a used module';
throws-like q[need QualifiedParamTypeModule; sub f(QualifiedParamTypeModule::Nope $x) { }],
    X::Parameter::InvalidType, 'also under a needed module';

is EVAL(q[package Pkg5 { class Bar { } }; sub f(Pkg5::Bar $x) { 1 }; f(Pkg5::Bar.new)]), 1,
    'a type a package block declares';
is EVAL(q[module A { module B { class C { } } }; sub f(A::B::C $x) { 1 }; f(A::B::C.new)]), 1,
    'a nested one';
is EVAL(q[sub f(IO::Path $x) { 1 }; f('a'.IO)]), 1, 'a core qualified type';
is EVAL(q[sub f(CORE::Int $x) { 1 }; f(1)]), 1, 'a pseudo-package qualified type';
is EVAL(q[use QualifiedParamTypeModule; sub f(QualifiedParamTypeModule::Known $x) { 1 };
    f(QualifiedParamTypeModule::Known.new)]), 1, 'a module\'s own type';

my $ran = False;
try EVAL q[$ran = True; sub g(Foo::Nope $x) { }];
nok $ran, 'nothing runs before the rejection';
