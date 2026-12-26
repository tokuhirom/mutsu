use v6;
use Test;

# `.package` of a `sub` declared in a method is the class the method was
# written in, also when the method is called on the type object.

plan 9;

class R {
    method m { sub g { }; &g.package.^name }
    method lexical { my sub g { }; my $x = &g; $x.package.^name }
    method inside { sub g { &?ROUTINE.package.^name }; g }
    method candidate { multi g(Int) { }; multi g(Str) { }; &g.candidates[0].package.^name }
    submethod BUILD { sub g { }; $*built = &g.package.^name }
}
is R.m, 'R', 'a sub in a method called on the type object';
is R.lexical, 'R', 'a `my sub` held in a variable';
is R.inside, 'R', '&?ROUTINE in the sub';
is R.candidate, 'R', 'a candidate of a multi';
{
    my $*built;
    my $r = R.new;
    is $*built, 'R', 'a sub in BUILD';
    is $r.m, 'R', 'the method called on an instance';
}

role P { method m { sub g { }; &g.package.^name } }
class C does P { }
is C.m, 'P', 'a sub in a method of a role';

class Outer::Inner { method m { sub g { }; &g.package.^name } }
is Outer::Inner.m, 'Outer::Inner', 'a class with a longer name';

sub top { }
is &top.package.^name, 'GLOBAL', 'a sub of the program';
