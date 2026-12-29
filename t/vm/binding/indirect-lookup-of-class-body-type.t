use v6;
use Test;

# `::('Name')` and `::<Name>` find the type that the bare word names, also one
# that the class body around a method declares with `my` (#25252).

plan 20;

class D {
    my class In { class Deep { }; method k { 3 } }
    my role R { }
    my enum E <ea eb>;
    my subset S of Int;
    method constant-name { ::('In') === In }
    method stash { ::<In> === In }
    method constant-inner { ::('In::Deep').^name }
    method variable($n) { ::($n) }
    method in-block { { ::('In') === In } }
    method calls { ::('In').k }
    method new-one { my $n = 'In'; ::($n).new ~~ In }
    method role { ::('R') === R }
    method enum { ::('E') === E }
    method key { ::('ea') === ea }
    method subset { 3 ~~ ::('S') and 'a' !~~ ::('S') }
    method late { ::('Late').^name }
    my class Late { }
}
ok D.constant-name, 'a constant name';
ok D.stash, 'a key of `::`';
is D.variable('In').^name, 'D::In', 'a name in a variable';
is D.variable('In::Deep').^name, 'D::In::Deep', 'a type inside it';
is D.constant-inner, 'D::In::Deep', '... by a constant name';
is D.variable('eb').value, 1, 'an enum key in a variable';
ok D.in-block, 'in a block of the method';
is D.calls, 3, 'a method call on it';
ok D.new-one, 'an object of it';
ok D.role, 'a role';
ok D.enum, 'an enum';
ok D.key, 'an enum key';
ok D.subset, 'a subset';
is D.late, 'D::Late', 'a class declared below the method';
is D.variable('Int').^name, 'Int', 'any other name';

grammar G { my class In { }; method m { ::('In').^name } }
is G.m, 'G::In', 'in a grammar';
module Mod { my class In { }; our sub f { ::('In').^name } }
{ my class In { }; is Mod::f(), 'Mod::In', 'the type of the module, not the caller' }

my \Term = 5;
{ my class Term { }; is ::<Term>.^name, 'Term', 'a type hides a term of an outer block' }
class Hides { my class Term { }; method m($n) { ::($n).^name } }
is Hides.m('Term'), 'Hides::Term', '... and in a class body';

my $Both = 5;
{ my class Both { }; is EVAL('$Both') + ::('$Both'), 10, 'a scalar beside a type of its name' }
