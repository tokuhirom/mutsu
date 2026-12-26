use Test;

# A constant or a member of a `my package` is the one of
# the scope the code is written in, also when the block that calls the code
# declares another of the same name (#24597).

plan 25;

constant c = 1;
constant list = (1, 2);
my package P {
    our class Q { method v { 1 } }
    our sub q { 1 }
    our constant k = 1;
}

sub method-reads { my class K { method z { c } }; K }
sub method-reads-list { my class K { method z { list.join } }; K }
sub role-method { my role R { method z { c } }; my class K does R { }; K }
sub list-attribute { my class K { has $.x = list }; K }
sub literal { "12" ~~ /<{c}>/; ~$/ }
sub assertion { so "1" ~~ /1 <?{ c == 1 }>/ }
sub rule { my regex r { <{c}> }; "12" ~~ /<r>/; ~$/ }
sub enum-value { my enum E (a => c); E::a.value }
sub member-type { P::Q.v }
sub member-routine { P::q() }
sub member-constant { P::k }
sub member-in-method { my class K { method z { P::Q.v + P::q() } }; K }

{
    constant c = 2;
    constant list = (3, 4);
    my package P {
        our class Q { method v { 2 } }
        our sub q { 2 }
        our constant k = 2;
    }
    is method-reads().z, 1, 'a constant in a method';
    is method-reads-list().z, '12', 'a constant that is no literal';
    is role-method().z, 1, 'a constant in a method of a role';
    is list-attribute().new.x.join, '12', 'a constant that is no literal there';
    is literal(), '1', 'a constant in the code of a regex literal';
    ok assertion(), 'in its assertion';
    is rule(), '1', 'in a regex declaration';
    is enum-value(), 1, "an enum's value";
    is member-type(), 1, 'a class of a package';
    is member-routine(), 1, 'a routine of a package';
    is member-constant(), 1, 'a constant of a package';
    is member-in-method().z, 2, 'both in a method';
    is c ~ list.join ~ P::Q.v ~ P::q() ~ P::k, '234222', 'the block has its own';
}

# What is nearer to the code than the constant.
class Constant { constant c = 3; method z { c } }
class Term { my \c = 3; method z { c } }
class Our { our constant c = 3; method z { c } }
class Key { my enum G <c d>; has $.x = c; method z { c.raku }; class Inner { method z { c.raku } } }
role Positional-Param[\c] { method z { c } }
role Type-Param[::c] { method z { c.raku } }
is Constant.z, 3, "a class's own constant";
is Term.z, 3, "a class's own sigilless variable";
is Our.z, 3, "a class's `our` constant";
is Key.z, 'G::c', "a key of a class's own enum";
is Key.new.x.raku, 'G::c', 'as the default of an attribute';
is Key::Inner.z, 'G::c', 'in a class nested in it';
is (class :: does Positional-Param[4] { }).z, 4, 'a parameter of a role';
is (class :: does Type-Param[Int] { }).z, 'Int', 'a type parameter of a role';
is (class { method z(\c) { c } }).z(7), 7, 'a parameter of the method';
is (class { method z { my \c = 9; c } }).z, 9, 'a variable of the method';

throws-like { P::zz() }, Exception, message => "Could not find symbol '\&zz' in 'P'",
    'the message names the package as written';
sub missing { P::zz() }
throws-like { missing() }, Exception, message => "Could not find symbol '\&zz' in 'P'",
    'in a sub too';
