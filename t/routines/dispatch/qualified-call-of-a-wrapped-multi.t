use Test;
plan 17;

# The wrapper of a multi runs when the multi is called through the name of its
# class, also when the class of the object has a multi of its own (#26053).

{
    my class A { multi method m(Int $a) { "A$a" } }
    my class B is A { multi method m($a) { "B$a" } }
    A.^find_method('m').wrap(-> $s, $a { 'w' ~ callsame });
    is B.new.A::m(1), 'wA1', 'an object';
    is B.A::m(1), 'wA1', 'a type object';
    is B.new.m('x'), 'Bx', "the wrapper stays out of the child's multi";
    throws-like { B.new.A::m('x') }, X::Multi::NoMatch,
        message => /'m(B:D: Str:D)'/, 'no candidate of the class takes the call';
}

{
    my class A { multi method m(Int $a) { "A$a" } }
    my class B is A { multi method m($a) { "B$a" } }
    B.^find_method('m').wrap(-> $s, $a { 'w' ~ callsame });
    is B.new.A::m(1), 'A1', "a wrapper of the child's multi does not run";
    is B.new.m('x'), 'wBx', '... but for a call of that one';
}

{
    my class A { method m(Int $a) { "A$a" } }
    my class B is A { method m($a) { "B$a" } }
    A.^find_method('m').wrap(-> $s, $a { 'v' ~ callsame });
    B.^find_method('m').wrap(-> $s, $a { 'w' ~ callsame });
    is B.new.A::m(1), 'vA1', 'only methods, both wrapped';
    is B.new.m(1), 'wB1', '... and the one of the child';
}

{
    my class A { multi method m(Int $a) { "A$a" } }
    my class B is A { multi method m($a) { 'B' ~ self.A::m(1) } }
    A.^find_method('m').wrap(-> $s, $a { 'w' ~ callsame });
    A.^find_method('m').wrap(-> $s, $a { 'v' ~ callwith($s, 7) });
    is B.new.A::m(1), 'vwA7', 'two wrappers, and callwith';
    is B.new.m('x'), 'BvwA7', 'a call from the overriding method';
}

{
    my class A { multi method m(Int $a) { "A$a" } }
    my class B is A { multi method m($a) { "B$a" } }
    A.^find_method('m').wrap(-> $s, $a { my &n = nextcallee; 'w' ~ n($s, $a + 1) });
    is B.new.A::m(1), 'wA2', 'nextcallee';
}

{
    my class A { multi method m(Int $a) { $a > 2 ?? 'e' !! "A" ~ samewith($a + 1) } }
    my class B is A { multi method m($a) { "B$a" } }
    is B.new.A::m(1), 'AAe', 'samewith stays in the named class';
    A.^find_method('m').wrap(-> $s, $a { 'w' ~ callsame });
    is B.new.A::m(3), 'we', '... and the last call of a wrapped one';
}

{
    my class Z { multi method m(Int $a) { "Z$a" } }
    my class A is Z { }
    my class B is A { multi method m($a) { "B$a" } }
    Z.^find_method('m').wrap(-> $s, $a { 'w' ~ callsame });
    is B.new.A::m(1), 'wZ1', 'a class that inherits the wrapped multi';
    is B.A::m(1), 'wZ1', '... with a type object';
    is B.new.Z::m(1), 'wZ1', 'the class that declares it';
    is A.new.m(1), 'wZ1', 'a call without a class name';
}
