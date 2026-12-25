use v6;
use Test;

# Errors about signatures, type subscripts, subscripts of a plain value and
# `does` on an Int or a Str (#23190).

plan 6;

sub refusal(Str $code) {
    try { EVAL $code; CATCH { default { return .message } } }
    'accepted'
}

subtest 'a quantifier its sigil refuses' => {
    plan 11;
    for (Q[sub f(+$v) { }], '+', '$'), (Q[sub f(+%v) { }], '+', '%'),
        (Q[sub f(**$v) { }], '**', '$'), (Q[sub f(**%v) { }], '**', '%'),
        (Q[sub f(**&v) { }], '**', '&'), (Q[sub f(**$) { }], '**', '$'),
        (Q[sub f(Int **$v) { }], '**', '$'), (Q[my &f = -> **$v { }], '**', '$'),
        (Q[class { method m(**$v) { } }], '**', '$') -> ($code, $quantifier, $sigil) {
        is refusal($code), "Parameter $quantifier quantifier not applicable to sigil '$sigil'", $code;
    }
    throws-like 'sub f(:$x, +$v) { }', X::Parameter::WrongOrder,
        parameter => '$v', after => 'named', 'the order of the parameters is judged first';
    lives-ok { EVAL Q[sub f(**@v) { @v }] }, 'an array takes the quantifier';
}

subtest 'a class that takes no type parameters' => {
    plan 5;
    for 'class L is List { }; L[Int]', 'class M is Map { }; my M[Int] $x',
        'class P { }; class Q is P { }; Q[Int]' -> $code {
        throws-like $code, X::NotParametric, $code;
    }
    lives-ok { EVAL 'class A is Array { }; A[Int]' }, 'a subclass of Array takes one';
    my $ran = False;
    try EVAL 'class L is List { }; $ran = True; L[Int]';
    nok $ran, 'the refusal comes before the unit runs';
}

subtest 'an index before the only item of a plain value' => {
    plan 5;
    sub message(\failure) { failure.exception.message }
    my $five = 5;
    is message($five[*-2]), 'Effective index out of range. Is: -1, should be in 0..0', 'a variable';
    is message("abc"[*-3]), 'Effective index out of range. Is: -2, should be in 0..0', 'a string';
    is message((a => 1)[*-2]), 'Effective index out of range. Is: -1, should be in 0..0', 'a Pair';
    sub type { Int }
    is message(type()[*-1]), 'Effective index out of range. Is: -1, should be in 0..0', 'a type object';
    is $five[*-1], 5, 'the last item is the value itself';
}

subtest '`does` with a list of roles or a value on an Int or a Str' => {
    plan 9;
    my role A { method a { 'a' } }
    my role B { method b { 'b' } }
    my enum E <x y>;
    my $int = 1;
    my $str = 's';
    my $key = x;
    my $mixed = 1 but A;
    for { $int does (A, B) }, { $int does 5 }, { $int does "x" }, { $int does (5,) },
        { $key does (A, B) }, { $mixed does (A, B) } -> &code {
        try code();
        is $!.message, q[Cannot use 'does' operator on an Int, did you mean 'but'?], 'an Int';
    }
    try $str does (A, B);
    is $!.message, q[Cannot use 'does' operator on a Str, did you mean 'but'?], 'a Str';
    $int does A;
    is $int.a, 'a', 'one role is mixed in';
    my $rat = 1.5;
    $rat does (A, B);
    is $rat.a ~ $rat.b, 'ab', 'a Rat takes a list of roles';
}

throws-like { 1 does class { } }, X::Mixin::NotComposable, message => /'<anon|'/,
    'an anonymous class is shown as one';

is (1 but (role { method a { 1 } }, role { method b { 2 } })).b, 2, '`but` takes a list on an Int';
