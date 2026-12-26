use Test;

# An enum, its keys and its type are names of the scope that declares them.

enum E <a b>;

{
    is OUTER::<a>, a, 'OUTER::<key>';
    is OUTERS::<b>, b, 'OUTERS::<key>';
    is UNIT::<b>, b, 'UNIT::<key>';
    is OUTER::a, a, 'OUTER::key';
    is OUTER::E::a, a, 'OUTER::Enum::key';
    is UNIT::E::b, b, 'UNIT::Enum::key';
    ok OUTER::E === E, 'OUTER::Enum';
    { is OUTER::OUTER::<a>, a, 'two scopes out' }
}
is UNIT::<b>, b, 'UNIT::<key> in the unit itself';
sub from-sub { OUTER::<a> }
is from-sub, a, 'from a sub';

{
    enum Inner <c d>;
    nok OUTER::<c>.defined, 'not a key of the scope itself';
    { is OUTER::<d>, d, 'a key of a block' }
}

{
    enum First <k l>;
    {
        enum Second <k m>;
        is OUTER::<k>.^name, 'First', 'past a key that hides it';
    }
}

# `my` types are lexical: no package lists them.
{
    my enum MyEnum <p q>;
    my class MyClass { }
    my subset MySubset of Int;
    nok OUR::.keys.grep(* eq 'MyEnum' | 'MyClass' | 'MySubset' | 'p'), 'OUR:: lists no my type';
    is-deeply MY::.keys.grep(* eq 'MyEnum' | 'MyClass').sort.List, <MyClass MyEnum>, 'MY:: does';
}
ok OUR::<E>:exists, 'OUR:: lists an our enum';
module M {
    my enum InModule <r s>;
    our sub keys { OUR::.keys.sort.List }
}
is-deeply M::keys(), ('&keys',), 'nor does the stash of a module';
is-deeply M::.keys.List, ('&keys',), '... from outside';

done-testing;
