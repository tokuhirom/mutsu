use Test;

plan 7;

# `Any.BIND-POS` wants a defined invocant: `$a[i] := v` on a `$` holding a
# type object dies with X::Multi::NoMatch instead of vivifying an Array, as
# in rakudo (#20576). Its associative twin `$d<k> := v` does vivify.

throws-like { my $e = 1; my $a; $a[1] := $e }, X::Multi::NoMatch,
    message => /'Cannot resolve caller BIND-POS(Any:U: Int:D, Int:D)'/,
    'binding an element of an undefined scalar dies';

throws-like { my Array $a; $a[0] := 5 }, X::Multi::NoMatch,
    message => /'BIND-POS(Array:U: Int:D, Int:D)'/,
    'a typed undefined scalar names its type';

{
    my $a;
    try { $a[0] := 5 };
    ok $a === Any, 'the scalar is left undefined';
}

{
    my $a;
    $a[0] = 5;
    is-deeply $a, $[5], 'an element assignment still vivifies';
}

{
    my $e = 1;
    my @a;
    @a[2] := $e;
    $e = 3;
    is @a[2], 3, 'an @-array element binds';
}

{
    my $e = 1;
    my $a = [];
    $a[1] := $e;
    $e = 3;
    is $a[1], 3, 'an element of a defined Array in a scalar binds';
}

{
    my @seen;
    class WithBindPos { method BIND-POS($i, \v) { @seen.push: $i } }
    my WithBindPos $w;
    $w[3] := 4;
    is-deeply @seen, [3], "a type object's own BIND-POS runs";
}
