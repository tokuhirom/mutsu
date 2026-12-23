use Test;

# A type's own `proto method` is a method of that name, so a composed role's
# `only` method is not taken (#23362).
plan 5;

role R { method m($x) { "role" } }
class A does R {
    proto method m(|) {*}
    multi method m(Int $x) { "int" }
    multi method m(Str $x) { "str" }
}
is A.new.m(1), "int", 'the class proto hides the role only method';
is A.new.m("a"), "str", 'every multi of the class is reachable';

role S does R {
    proto method m(|) {*}
    multi method m(Int $x) { "s-int" }
}
class B does S { }
is B.new.m(1), "s-int", 'a role proto hides the only method of the role it composes';
is (5 but S).m(1), "s-int", 'the same for a mixin';

class C does R { }
is C.new.m(1), "role", 'without a proto the role method is taken';
