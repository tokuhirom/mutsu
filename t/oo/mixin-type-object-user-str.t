use Test;

# A role mixed into a user type object keeps the base class's own `Str` and
# `Stringy` for `.Str`, prefix `~` and interpolation (#21589).

plan 9;

role R { }
class C { method Str { "c!" } }
my $c = C but R;
is $c.Str, 'c!', '.Str of a mixed type object calls the class Str';
is ~$c, 'c!', 'prefix ~ too';
is "$c", 'c!', 'interpolation too';
is (C.new but R).Str, 'c!', 'a mixed instance still does';

class D { method Stringy { "d-stringy" } }
my $d = D but R;
is ~$d, 'd-stringy', 'prefix ~ calls the class Stringy';
is "$d", 'd-stringy', 'interpolation too';

class E { method Str { self.^name ~ '/' ~ self.DEFINITE } }
is (E but R).Str, 'E+{R}/False', 'self is the mixed type object';

role R2 { method Str { "r2" } }
is (C but R2).Str, 'r2', "a composed role's Str still wins";

class F { }
is (F but R).gist, '(F+{R})', 'a class without Str keeps the gist';
