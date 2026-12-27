use v6;
use Test;

# A role parameterized by a value where a type goes: the argument is the value,
# not a type of that spelling (#25137).

plan 22;

role R[$c] { }
role Code[&c] { }
sub code($x) { $x }
constant K = 5;
constant k = 6;
enum E <a B>;

{
    my Code[&code] $x = Code[&code].new;
    ok $x.defined, 'a routine';
    class Coded does Code[&code] { }
    $x = Coded.new;
    isa-ok $x, Coded, 'an object of a class that does it';
    my Code[&code] @a = Code[&code].new, Coded.new;
    is @a.elems, 2, 'elements';
    my class Holder { has Code[&code] $.x }
    ok Holder.new(x => Coded.new).x.defined, 'an attribute';
    sub take(Code[&code] $x) { 'taken' }
    is take(Coded.new), 'taken', 'a parameter';
    ok Coded ~~ Code[&code], 'a smartmatch of the class';
}

{
    my Code[&sin] $x = Code[&sin].new;
    ok $x.defined, 'a routine of the setting';
}

{
    my R[K] $x = R[5].new;
    ok $x.defined, 'an uppercase constant';
    my R[k] $y = R[6].new;
    ok $y.defined, 'a lowercase constant';
    dies-ok { $y = R[7].new }, 'another number is refused';
    class Five does R[K] { }
    my R[5] $z = Five.new;
    ok $z.defined, 'a class composed with the constant';
}

{
    my R[a] $x = R[a].new;
    ok $x.defined, 'an enum value';
    dies-ok { $x = R[B].new }, 'another value of the enum is refused';
    my R[E::a] $y = R[a].new;
    ok $y.defined, 'a qualified enum value';
    my R[Less] $z = R[Less].new;
    ok $z.defined, 'an enum value of the setting';
}

{
    my R[True] $x = R[True].new;
    ok $x.defined, 'True';
    my R[False] $y = R[False].new;
    ok $y.defined, 'False';
    dies-ok { $y = R[True].new }, 'False takes no True';
    my R[Inf] $z = R[Inf].new;
    ok $z.defined, 'Inf';
}

{
    my R[(1, 2)] $x = R[(1, 2)].new;
    ok $x.defined, 'a list';
    dies-ok { $x = R[(1, 3)].new }, 'another list is refused';
}

{
    my $v = 5;
    my R[$v] $x = R[$v].new;
    ok $x.defined, 'a variable';
}
