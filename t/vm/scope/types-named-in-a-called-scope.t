use Test;

# A type name means the type of the scope it is written in, also when the code
# is called from a block that declares a type of the same spelling (#24597).

plan 37;

my class A { method v { 'outer' } }
my role R { method r { 'outer' } }
my class Holder { class Inner { method v { 'outer' } } }
my subset Positive of Int where * > 0;
my $A = 7;
my $made = A.new;

sub parent    { my class K is A { }; K }
sub composed  { my class K does R { }; K }
sub attribute { my class K { has A $.a; has A @.l; has A $.made .= new; has $.free = A.new; has Positive $.p }; K }
sub in-role   { my role K { has A $.made .= new; method z { A.v } }; K }
sub methods   {
    my class K {
        method z { A.v }
        method block { { A.v }() }
        method mapped { (1, 2).map({ A.v }).join(',') }
        method typed { my A $x = A.new; $x.v }
        method default($x = A.v) { $x }
        method matches($x) { $x ~~ A }
        method given($x) { given $x { when A { 'A' }; default { 'other' } } }
        method nested { Holder::Inner.v }
        method role { R.new.r }
        method beside { my $B = $A; A.v }
        method takes(A $x) { $x.v }
        submethod TWEAK { $!tweaked = A.v }
        has $.tweaked;
    }
    K
}
sub routine($x = A.v) { sub g { A.v }; ($x, g(), (1, 2).map({ A.v }).join(',')) }
my class Direct { has $.a = A.new; has A $.typed .= new; method z { A.v }; method default($x = A.v) { $x } }

{
    my class A { method v { 'inner' } }
    my role R { method r { 'inner' } }
    my class Holder { class Inner { method v { 'inner' } } }
    my subset Positive of Int where * < 0;
    my $A = 8;

    is parent().v, 'outer', 'the parent of a class declared in a sub';
    is composed().r, 'outer', 'its role';

    my $k = attribute().new;
    is $k.a.v, 'outer', 'the type of an attribute';
    is $k.l.of.v, 'outer', 'the element type of an array attribute';
    is $k.made.v, 'outer', '`has A $.a .= new`';
    is $k.free.v, 'outer', 'the default of an untyped attribute';
    is attribute().^attributes[0].type.^name, 'A', 'the name of the type is as written';
    dies-ok { attribute().new(a => A.new) }, 'an object of the type of the calling block is refused';
    lives-ok { attribute().new(a => $made) }, 'one of the outer type is taken';
    is attribute().new(p => 3).p, 3, 'a subset is that of the declaration';
    dies-ok { attribute().new(p => -3) }, '... and checks its own condition';

    is in-role().new.made.v, 'outer', 'an attribute of a role';
    is in-role().new.z, 'outer', 'a method of a role';

    my $m = methods().new;
    is $m.z, 'outer', 'a method';
    is $m.block, 'outer', 'a block in a method';
    is $m.mapped, 'outer,outer', 'the block of a .map';
    is $m.typed, 'outer', 'a typed variable';
    is $m.default, 'outer', 'the default of a parameter';
    nok $m.matches(A.new), 'a smartmatch refuses the type of the calling block';
    ok $m.matches($made), '... and takes the outer one';
    is $m.given($made), 'A', '`when A`';
    is $m.given(A.new), 'other', '... of another object';
    is $m.nested, 'outer', 'a type in a type';
    is $m.role, 'outer', 'a role';
    is $m.beside, 'outer', 'a type beside a scalar of the name';
    is $m.takes($made), 'outer', 'a parameter';
    is $m.tweaked, 'outer', 'TWEAK';

    is routine()[0], 'outer', 'the default of a parameter of a sub';
    is routine()[1], 'outer', 'a sub in a sub';
    is routine()[2], 'outer,outer', 'the block of a .map in a sub';

    is Direct.new.a.v, 'outer', 'the default of an attribute of a class beside the type';
    is Direct.new.typed.v, 'outer', '... of a typed one';
    is Direct.default, 'outer', '... and of a parameter';
    is A.v, 'inner', 'the block keeps its own type';
}

{
    my class Own { my class B { method v { 'own' } }; has $.b = B.new; method z($x = B.v) { $x } }
    my class B { method v { 'outside' } }
    is Own.new.b.v, 'own', 'a type of the class body is nearer than one outside';
    is Own.z, 'own', '... for a parameter too';
}
{
    constant C = 5;
    {
        my class C { method v { 'class' } }
        my class K { method z { C.v } }
        is K.z, 'class', 'a type is nearer than an outer constant';
    }
}
