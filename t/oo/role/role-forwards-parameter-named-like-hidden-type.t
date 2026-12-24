use Test;

# `does Inner[Kind]` passes the role's own parameter `Kind`, whatever another
# block calls a type (#23724).

plan 4;

{ my class Kind { } }
{ my role Other { } }

my role Inner[::K] { method in { K } }
my role Outer[::Kind] does Inner[Kind] { }
is Outer[Int].new.in, Int, 'a pun';

my class C does Outer[Str] { }
is C.new.in, Str, 'a class';

my role Two[::A, ::B] { method both { (A, B) } }
my role Mid[::Other, ::Kind] does Two[Kind, Other] { }
is-deeply Mid[Int, Str].new.both, (Str, Int), 'two parameters, swapped';

my class Shown { }
my role Visible[::Shown] does Inner[Shown] { }
is Visible[Rat].new.in, Rat, 'a parameter that hides a visible type';
