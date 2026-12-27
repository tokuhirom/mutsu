use Test;

# `our \x` keeps the word `x` where its scope also declares a type or a package
# of the name; the package's symbol `x` is the type (#25177).

plan 14;

{ our \a1 = 1; class a1 { }; is a1, 1, 'a class after the term' }
{ class a2 { }; our \a2 = 2; is a2, 2, 'a class before the term' }
{ our \a3 = 3; package a3 { }; is a3, 3, 'a package' }
{ our \a4 = 4; my class a4 { }; is a4, 4, 'a my class' }
{ our \a5 = 5; enum a5 <a5x a5y>; is a5, 5, 'an enum' }
{ our \a6 = 6; subset a6 of Int; is a6, 6, 'a subset' }
{ our \a7 = 7; role a7 { }; is a7, 7, 'a role' }
{ our \a8 = 8; class a8 { }; sub f { a8 }; is f, 8, 'read from a sub' }
{ our \a9 = 9; class a9 { }; is EVAL('a9 + 1'), 10, 'read from an EVAL' }
{ our \b1 = [1]; class b1 { }; b1.push: 2; is b1, [1, 2], 'an array' }
{ our \b2 = 1; class b2 { }; my b2 $v; is $v.^name, 'b2', 'the name of a type is the class' }
{ our \b3 = 1; class b3 { method m { 5 } }; is OUR::b3.m, 5, 'the symbol of the package is the class' }
module Terms { our \b4 = 1; class b4 { }; our sub term { b4 } }
is Terms::term(), 1, 'in a module';
is Terms::b4.^name, 'Terms::b4', 'whose symbol is the class';
