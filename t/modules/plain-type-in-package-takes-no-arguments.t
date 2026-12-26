use Test;

# `S[Int]` for a type that takes no parameters is refused where it is written,
# in a package too, and a type of the same name in another scope is no reason.

plan 14;

sub refused(Str $code, Str $name) {
    throws-like $code, Exception, message => /"$name cannot be parameterized"/, $code;
}

refused 'module M { subset S of Int; my S[Int] $x }', 'M::S';
refused 'package M { subset S of Int; our S[Int] $x }', 'M::S';
refused 'module M { class C { }; my C[Int] $x }', 'M::C';
refused 'module M { enum E <a b>; my E[Int] $x }', 'E';
refused 'module M { subset S of Int; { my S[Int] $x } }', 'M::S';
refused 'module M { subset S of Int; sub f(S[Int] $x) { } }', 'M::S';
refused 'module Attr { subset T of Int; class D { has T[Int] $.x } }', 'Attr::T';
refused 'module M { subset S of Int }; my M::S[Int] $x', 'M::S';
refused 'class A { class S { }; my S[Int] $x }', 'A::S';

sub accepted(Str $code) { lives-ok { EVAL $code }, $code }
use MONKEY-SEE-NO-EVAL;

accepted 'class A1 { class S { } }; role S[::T] { }; my S[Int] $x';
accepted 'module A2 { subset S of Int }; role S[::T] { }; my S[Int] $x';
accepted 'module A3 { my class S { } }; module B3 { role S[::T] { }; my S[Int] $x }';
accepted '{ my class S { } }; { my role S[::T] { }; my S[Int] $x }';
accepted 'module A4 { class S is Array { }; my S[Int] $x }';
