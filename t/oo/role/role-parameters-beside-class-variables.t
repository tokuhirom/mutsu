use Test;

# The parameters of a role belong to the role's body, the `my` variables of a
# class to the class's: neither answers for the other when they share a name.

plan 24;

role W[$k] { method m { $k } }

class C does W["x"] { my $k = "cls"; method kk { $k } }
is C.kk, 'cls', 'a method of the class reads its own variable';
is C.m, 'x', 'a method of the role reads the parameter';
is C.new.kk ~ C.new.m, 'clsx', 'also on an object';

class Also { also does W["i"]; my $k = "cls"; method kk { $k } }
is Also.kk ~ Also.m, 'clsi', '`also does`';

class Changed does W["z"] { my $k = "f"; method kk { $k }; method set { $k = "g" } }
Changed.set;
is Changed.kk ~ Changed.m, 'gz', 'a store into the variable of the class leaves the parameter';

class InSub does W["h"] { my $k = "cls"; sub ks { $k }; method kk { ks() } }
is InSub.kk ~ InSub.m, 'clsh', 'the class reads it in a sub';

role S[$k] { sub s { $k }; method m { s() } }
class RoleSub does S["x"] { my $k = "cls"; method kk { $k } }
is RoleSub.kk ~ RoleSub.m, 'clsx', 'the role reads it in a sub';

role A[@k] { method m { @k.join } }
class Arr does A[[1, 2]] { my @k = 5; method kk { @k.join } }
is Arr.kk, '5', 'an array of the class';
is Arr.m, '12', 'an array parameter';

role N[:$k] { method m { $k } }
class Named does N[:k<n>] { my $k = "cls"; method kk { $k } }
is Named.kk ~ Named.m, 'clsn', 'a named parameter';

role Lex[$k] { my $z = "rz"; method m { $k }; method z { $z } }
class Both does Lex["x"] { my $k = "cls"; my $z = "cz"; method kk { "$k$z" } }
is Both.kk, 'clscz', 'a variable of the role body as well: the class';
is Both.m ~ Both.z, 'xrz', 'and the role';

role Deep does W["d"] { }
class Through does Deep { my $k = "cls"; method kk { $k } }
is Through.kk ~ Through.m, 'clsd', 'a role that comes through another role';

class Parent { my $k = "par"; method pk { $k } }
class Child is Parent does W["q"] { }
is Child.pk ~ Child.m, 'parq', 'a method of a parent of the composing class';

class Two does W["2"] { my $k = "two"; method kk { $k } }
is (C.kk, C.m, Two.kk, Two.m).join(' '), 'cls x two 2', 'two classes that compose the role';

role Attr[$k] { has $.a = $k; method m { $k } }
class WithAttr does Attr["at"] { my $k = "cls"; method kk { $k } }
is WithAttr.new.a ~ WithAttr.kk ~ WithAttr.m, 'atclsat', 'the default of an attribute of the role';

role Closed[$k] { method c { -> { $k } } }
class WithClosure does Closed["cl"] { my $k = "cls"; method c2 { -> { $k } } }
is WithClosure.c.() ~ WithClosure.c2.(), 'clcls', 'closures made in the methods';

{
    my $of-role = WithClosure.c;
    $of-role();
    is WithClosure.c2.(), 'cls', 'a call of the closure of the role leaves the variable of the class';
}

class Tweaked does W["t"] { my $k = "cls"; has $.seen; submethod TWEAK { $!seen = $k } }
is Tweaked.new.seen ~ Tweaked.m, 'clst', 'TWEAK of the class';

role Tw[$k] { has $.seen; submethod TWEAK { $!seen = $k } }
class RoleTweaked does Tw["rt"] { my $k = "cls"; method kk { $k } }
is RoleTweaked.new.seen ~ RoleTweaked.kk, 'rtcls', 'TWEAK of the role';

role T[::T] { method t { T.^name } }
class Typed does T[Int] { method own { "own" } }
is Typed.t, 'Int', 'a type parameter';

{
    my %seen;
    for ^400 { %seen{C.kk ~ C.m ~ Child.pk ~ Through.m}++ }
    is-deeply %seen, %(clsxpard => 400), 'the same answers when the methods are hot';
}

class Outer { my $k = "out"; my role In[$k] { method m { $k } }; class Inner does In["in"] { method kk { $k } } }
is Outer::Inner.m, 'in', 'a role declared beside a variable of the name of its parameter';
is Outer::Inner.kk, 'out', 'the class reads the variable around it';
