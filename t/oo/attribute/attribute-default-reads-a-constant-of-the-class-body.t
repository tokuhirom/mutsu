use Test;

# The default of an attribute reads a `my constant $D` of its class body, which
# is a lexical of that body as a `my $D` is.

plan 21;

{
    my class A { my constant $D = 1; has $.t = $D }
    is A.new.t, 1, 'a default that is the constant';
    my class B { my constant $D = 1; has Int $.t = $D + 1; has Str $.s = "<$D>" }
    is B.new.t, 2, 'an expression with the constant, typed';
    is B.new.s, '<1>', 'a string with the constant';
}
class Cd::E { my constant $D = 3; my constant $F = $D * 2; has Int $.t = $F; has Int $.u = $D }
is Cd::E.new.t, 6, 'a constant made from another one, in a class with a compound name';
is Cd::E.new.u, 3, 'and that other one';
{
    my $D = 50;
    my class G { my constant $D = 4; has $.t = $D; has $.c = { $D }; method m { $D } }
    is G.new.t, 4, 'a variable of that name around the class is another one';
    is G.new.c.(), 4, 'for a closure too';
    is G.new.m, 4, 'and for a method';
    is $D, 50, 'the variable keeps its value';
}
{
    my class H { my constant $D = 5; has $.t = $D }
    my class I { my constant $D = 6; has $.t = $D }
    is H.new.t ~ I.new.t, '56', 'two classes with a constant of one name';
    my class J is H { has $.v = 1 }
    is J.new.t, 5, 'a subclass';
}
{
    my role R { my constant $D = 7; has $.t = $D }
    my class K does R { }
    is K.new.t, 7, 'a role';
    is R.new.t, 7, 'a punned role';
}
{
    my class L { my constant $D = [1, 2]; has @.t = $D.list; has $.u = $D[1] }
    is L.new.t, (1, 2), 'a constant that holds an array';
    is L.new.u, 2, 'an element of it';
}
{
    my class M { my constant $D = 8; has $.t; submethod TWEAK { $!t = $D } }
    is M.new.t, 8, 'TWEAK reads it';
    my class N { my constant $D = 9; has $.t = (sub { $D })() }
    is N.new.t, 9, 'a sub in the default reads it';
    my class O { my constant $D = 10; has $.t is rw = $D; method set($x = $D) { $!t = $x + 1; self } }
    is O.new.set.t, 11, 'a parameter default reads it';
}
is EVAL(q[class P { my constant $D = 12; has Int $.t = $D }; P.new.t]), 12, 'a class in an EVAL';
sub made { my class Q { my constant $D = 13; has $.t = $D }; Q.new.t }
is made() + made(), 26, 'a class in a routine';
{
    my class S { our constant $D = 14; constant $E = 15; has $.t = $D + $E }
    is S.new.t, 29, '`our constant` and a plain `constant`';
}
