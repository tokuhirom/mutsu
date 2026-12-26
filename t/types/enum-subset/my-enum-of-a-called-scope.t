use Test;

# A `my enum` is a type of its own: a sub or a class that names it, or one of
# its keys, means the one it was written with, also when the block that calls it
# declares an enum of the same name or a key of the same spelling (#24597).

plan 22;

my enum E <a b>;

sub named { E.keys.sort.join }
sub key { a }
sub full-key { E::a }
sub converts($x) { E($x) }
sub method-names { my class K { method z { E.keys.sort.join } }; K }
sub method-key { my class K { method z { a } }; K }
sub method-full-key { my class K { method z { E::a } }; K }
sub attribute { my class K { has E $.x is rw = a }; K }
sub parameter { my class K { method z(E $x) { $x } }; K }
my $outer = a;

{
    my enum E <c d>;
    is named(), 'ab', 'a sub names its enum';
    is full-key().raku, 'E::a', 'a key by its full name';
    is converts(1), 'b', 'a conversion';
    is method-names().z, 'ab', 'a method of a class of the sub';
    is attribute().new.x, 'a', "an attribute's type and default";
    my $k = attribute().new;
    $k.x = $outer;
    is $k.x, 'a', 'an assignment to the attribute';
    dies-ok { $k.x = c }, "the calling block's enum is another type";
    is parameter().z($outer), 'a', "a parameter's type";
    nok $outer ~~ E, 'nor does a smartmatch take them for one';
    is E.keys.sort.join, 'cd', 'the block names its own';
    is c.raku, 'E::c', 'with its own keys';
}
{
    my enum F <b a>;
    is key().raku, 'E::a', 'a key, with the key of another enum around the call';
    is method-key().z.raku, 'E::a', 'in a method too';
}
{
    my enum E <b a>;
    is method-full-key().z.value, 0, 'a full name of a key of both enums';
}
{
    my enum G <p q>;
    sub nested { G.keys.sort.join ~ G(1) }
    { my enum G <r s>; is nested(), 'pqq', 'an enum of a block' }
}

{
    my class C { my enum H <x y>; has $.v = y; method m { H.keys.sort.join ~ x.raku } }
    my enum H <y x>;
    is C.new.v.raku, 'H::y', "a key of a class's own enum as a default";
    is C.m, 'xyH::x', "the class's enum in its method";
}
{
    module M { my enum I <m n>; our sub f { I.^name ~ n.raku } }
    is M::f(), 'II::n', "a module's enum in its sub";
    nok M::.keys.grep('I'), 'no stash of a module lists a `my enum`';
}

{
    my class A { method COERCE($x) { self.new }; method v { 1 } }
    sub convert { A(1).v }
    { my class A { method COERCE($x) { self.new }; method v { 2 } }; is convert(), 1, 'a conversion to a class' }
}

is E.^name, 'E', 'the name has no trace of the declaration';
is E::.keys.sort.join, 'ab', "nor has the enum's stash";
