use v6;
use Test;

# The routines of a `my class` in a module are not members of the module.

plan 3;

module M {
    my class A { our sub f { 'f' } }
    our sub inside { A::f() ~ &A::f.name }
}

is M::inside(), 'ff', 'the module itself reaches them';
nok &M::A::f.defined, 'code outside does not, as a code object';
nok ::('&M::A::f').defined, 'nor by a symbolic name';
