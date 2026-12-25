use Test;

# An attribute of the class itself starts as the type object of its type (#24176).

plan 10;

class C {
    my C $.self;
    my Int $.int;
    my $.plain;
    my ::?CLASS $.own;
    our Str $.str;
    my UInt $.subset;
    my Int $.set = 4;
}
ok C.self === C, 'the class it is declared in';
ok C.int === Int, 'a core type';
ok C.plain === Any, 'Any without a type';
ok C.own === C, '::?CLASS';
ok C.str === Str, 'our';
ok C.subset === UInt, 'a subset';
is C.set, 4, 'an initializer';
C.int = 3;
is C.int, 3, 'an assignment';

role R { my Int $.x; my @.list }
class D does R { }
ok D.x === Int, 'from a role';
is-deeply D.list, [], 'an Array attribute from a role';
