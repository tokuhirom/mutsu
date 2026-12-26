use v6;
use Test;

# A type, an enum's value and any other term without a container answer `.VAR`
# with themselves (#24663).

plan 20;

class W { method m { W.VAR.^name } }
enum E <a b>;
role R { }
subset S of Int;
module M { class In { } }

ok Int.VAR =:= Int, 'a core type';
is Int.VAR.gist, '(Int)', 'its gist';
is W.VAR.^name, 'W', 'a class of the program';
is W.m, 'W', 'in one of its methods';
is E.VAR.^name, 'E', 'an enum';
is a.VAR.WHAT.gist, '(E)', "an enum's value";
is R.VAR.^name, 'R', 'a role';
is S.VAR.^name, 'S', 'a subset';
is M::In.VAR.^name, 'M::In', 'a class in a module';
is Array[Int].VAR.^name, 'Array[Int]', 'a parameterized type';
sub captured(::T $x) { T.VAR.^name }
is captured(1), 'Int', 'a type capture';
role Of[::T] { method m { T.VAR.^name } }
is Of[Int].new.m, 'Int', "a role's type parameter";
is Int:D.VAR.^name, 'Int:D', 'a type with a smiley';
is EVAL('Int.VAR.^name'), 'Int', 'in an EVAL';

my \item = $ = Int;
is item.VAR.^name, 'Scalar', 'a sigilless name of a container has one';
sub outer-item { item.VAR.^name }
is outer-item(), 'Scalar', 'also from a sub';
my \bare = Int;
is bare.VAR.^name, 'Int', 'a sigilless name of a type has none';
my class Pad { my \slot = $ = 4; method m { slot.VAR.^name } }
is Pad.m, 'Scalar', 'a sigilless name of a class body, in a method';
my class Own { method m { ::?CLASS.VAR } }
is Own.m.^name, 'Own', '`::?CLASS`';
my $x = Int;
is $x.VAR.^name, 'Scalar', 'a scalar has one';
