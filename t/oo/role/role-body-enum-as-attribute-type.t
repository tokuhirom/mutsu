use Test;

# An attribute of a role may have a `my enum` of the role body as its type.
# A class composing the role checks values against that enum (#24480).

plan 13;

{
    my role R { my enum E <Aa Bb>; has E $.T; method set { $!T = Bb } }
    my class C does R { }
    my $c = C.new;
    is $c.T.^name, 'E', 'an unset attribute holds the enum type';
    nok $c.T.defined, '... undefined';
    $c.set;
    is $c.T, 'Bb', 'a value of the enum is accepted';
    throws-like { C.new(:T(5)) }, X::TypeCheck::Assignment, 'any other value is not',
        message => /'expected E but got Int'/;
}

{
    my role R { my enum E <Aa Bb>; has E $.T = Bb }
    my class C does R { }
    is C.new.T, 'Bb', 'a default';
    is (1 but R).T, 'Bb', 'a default, mixed into a value';
}

{
    my role R { my enum E <Aa Bb>; has E:D $.T = Aa }
    my class C does R { }
    is C.new.T, 'Aa', 'a type with a smiley';
}

{
    my role R {
        my enum E <Aa Bb>;
        has E @.list;
        has E %.map;
        method set { @!list = Aa, Bb; %!map<a> = Bb }
    }
    my class C does R { }
    my $c = C.new;
    $c.set;
    is $c.list.join(','), 'Aa,Bb', 'elements of an array attribute';
    is $c.map<a>, 'Bb', 'values of a hash attribute';
}

{
    my role R[$z] { my enum E <Aa Bb>; has E $.T = Bb }
    my class C does R[2] { }
    is C.new.T, 'Bb', 'a role with parameters';
}

{
    my role R { my enum E <Aa Bb>; has E $.T = Bb }
    my role S does R { }
    my class C does S { }
    is C.new.T, 'Bb', 'through another role';
}

{
    my role R1 { my enum E <Aa Bb>; has E $.one = Bb }
    my role R2 { my enum E <Cc Dd>; has E $.two = Dd }
    my class C does R1 does R2 { }
    is C.new.one, 'Bb', 'two roles, each with an enum of the same name';
    is C.new.two, 'Dd', '... the second one';
}
