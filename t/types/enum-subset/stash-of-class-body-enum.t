use Test;

# The stash of an enum or a class that a class body declares, read inside that
# class, and other small rows of #25457. Every expected value is Rakudo's.

plan 16;

{
    my class C {
        my enum E <a b>;
        our $body = E::.keys.sort.join(",");
        method keys  { E::.keys.sort.join(",") }
        method elems { E::.elems }
        method vals  { E::.values.sort(*.Int).join(",") }
        method one   { E::<b> }
        sub inner    { E::.keys.sort.join(",") }
        method sub   { inner }
        method block { my $r; { $r = E::.keys.sort.join(",") }; $r }
    }
    is $C::body, "a,b", 'a statement of the class body reads its my enum';
    is C.keys, "a,b", 'a method reads the keys of the class\'s my enum';
    is C.elems, 2, '.elems of the stash';
    is C.vals, "a,b", '.values of the stash';
    is C.one, "b", 'one key of the stash';
    is C.sub, "a,b", 'a sub of the class';
    is C.block, "a,b", 'a block in a method';
}

{
    class Outer {
        enum F <c d>;
        method keys { F::.keys.sort.join(",") }
        class Inner { method keys { F::.keys.sort.join(",") } }
    }
    is Outer.keys, "c,d", 'an our enum of the class';
    is Outer::Inner.keys, "c,d", 'a class inside the class';
}

{
    my enum G <p q>;
    class Near {
        my enum G <r s>;
        method keys { G::.keys.sort.join(",") }
    }
    is Near.keys, "r,s", 'the enum of the class is nearer than the one around it';
    is G::.keys.sort.join(","), "p,q", 'and the one around it is as it was';
}

{
    is (3, 1|2, 5).min(:p).raku, '(0 => 3,)', 'min(:p) beside a junction that ties';
    is (3, 3|4).max(:k).raku, '(0,)', 'max(:k) too';
}

{
    my role R { }
    is Pair.new("k" but R, 1).raku, ':k(1)', 'a Str key with a role is the string';
    is Pair.new("k" but R, True).raku, ':k', 'also of a True value';
    is Pair.new("a b" but R, 1).raku, '"a b" => 1', 'and of one that is no identifier';
}
