use Test;

# Behind the values of an enum, `does` is the operator, applied to the enum's
# type object (#25098).

plan 13;

role R { method z { 5 } }

{
    my $x = (enum E1 <a b> does R);
    is $x.^name, 'Map+{R}', 'the enum statement answers its map, with the role in it';
    is $x.z, 5, 'and the role is composed';
    nok E1.^does(R), 'the enum itself does not do the role';
}

{
    enum E2 <c d> does role { method q { 1 } }
    is E2::c.value, 0, 'an anonymous role behind the values';
}

is (Map.new((a => 1)) but R).gist, 'Map+{R}.new((a => 1))', 'the gist of a Map names the role';
is (Map.new((a => 1)) but R).raku, 'Map+{R}.new((:a(1)))', 'and so does its .raku';
is ({ a => 1 } but R).raku, '{:a(1)}', 'that of a Hash does not';

sub refusal($code) {
    try EVAL $code;
    $!
}

is refusal('role Q { }; enum E3 <a3 b3> does Q does Q; 1').message,
    "Operators 'does' and 'does' are non-associative and require parentheses",
    'two of them need parentheses';
is refusal('enum E4 <a4 b4> cmp 3 cmp 4; 1').message,
    "Operators 'cmp' and 'cmp' are non-associative and require parentheses",
    'as other operators there do';
isnt refusal('enum E5 <a5 b5> does Nope; 1'), Nil, 'an unknown role is refused';

{
    my $e = refusal('enum E does Foo <a>');
    isa-ok $e, X::InvalidType, 'an unknown role ahead of the values';
    is $e.typename, 'Foo', 'names it';
    is $e.pre, 'enum E does Foo', 'and is shown behind the name';
}
