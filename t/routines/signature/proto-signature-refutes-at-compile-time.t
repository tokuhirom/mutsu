use v6;
use Test;

# rakudo's optimizer binds a statically typed call against the signature of
# its family's `proto` before anything runs, wherever the proto is declared,
# and an EVAL'd unit's calls against the routine around it (#24135).

plan 32;

sub refused($code, $signature, $what) {
    try EVAL $code;
    isa-ok $!, X::TypeCheck::Argument, "$what: refused";
    is $!.message.lines[0], "Calling f(Str) will never work with $signature", "$what: message";
}

refused 'my proto f(Int $x) { * }; my multi f($x) { 1 }; f("a")',
    'signature of the proto (Int $x)', 'a proto of the unit';
refused '{ my proto f(Int $x) { * }; my multi f($x) { 1 }; my &c = { f("a") }; c() }',
    'signature of the proto (Int $x)', 'a closure in the block of the proto';
refused 'sub r { my proto f(Int $x) { * }; my multi f($x) { 1 }; my &c = { f("a") }; c() }; r',
    'signature of the proto (Int $x)', 'a closure in the routine of the proto';
refused 'my proto f(Int $x) { * }; my multi f(Num $x) { 1 }; f("a")',
    'signature of the proto (Int $x)', 'a proto that refuses what its candidates do';
refused 'my proto f() { * }; my multi f($x) { 1 }; f("a")',
    'signature of the proto ()', 'a proto without parameters';
refused 'my proto f(Int $x --> Int) { * }; my multi f($x) { 1 }; my $k = 3; f("x$k")',
    'signature of the proto (Int $x --> Int)', 'an interpolated string';
refused 'my proto f(Int $x) { my $y; {*} }; my multi f($x) { 1 }; f("a")',
    'any of these multi signatures:', 'a proto with a body';

# In an EVAL, nothing of the EVAL'd unit runs.
{
    my $ran = 0;
    my proto f(Int $x) { * }
    my multi f($x) { 'default' }
    throws-like { EVAL q[$ran++; f('a')] }, X::TypeCheck::Argument,
        'a block\'s family called from an EVAL',
        message => /'Calling f(Str) will never work with signature of the proto (Int $x)'/;
    is $ran, 0, '... before the EVAL runs';
    is EVAL(q[my $s = 'a'; f($s)]), 'default', 'an untyped variable goes to the candidates';
    is EVAL(q[f(3)]), 'default', 'a call the proto takes runs';
}
{
    my $ran = 0;
    my sub f(Int $x) { 'only' }
    throws-like { EVAL q[$ran++; f('a')] }, X::TypeCheck::Argument,
        'a block\'s sub called from an EVAL',
        message => /'Calling f(Str) will never work with declared signature (Int $x)'/;
    is $ran, 0, '... before the EVAL runs';
}
{
    my $ran = 0;
    my multi f(Int $x) { 'int' }
    my multi f(Num $x) { 'num' }
    throws-like { EVAL q[$ran++; f('a')] }, X::TypeCheck::Argument,
        'a block\'s multi called from an EVAL',
        message => /'Calling f(Str) will never work with any of these multi signatures:'/;
    is $ran, 0, '... before the EVAL runs';
    is EVAL(q[my multi f(Str $x) { 'str' }; f('a')]), 'str', 'a candidate the EVAL adds';
}

# What rakudo leaves to the dispatcher, which does not ask the proto's types.
is EVAL(q[my proto f(Int $x = 3) { * }; my multi f($x) { 'default' }; f('a')]), 'default',
    'a proto parameter with a default';
is EVAL(q[my proto f(Int $x is rw) { * }; my multi f($x) { 'default' }; f('a')]), 'default',
    'an `is rw` proto parameter';
is EVAL(q[my proto f(Int $x) { * }; my multi f($x) { 'outer' }; { my proto f($x) { * }; my multi f($x) { 'inner' }; f('a') }]),
    'inner', 'an inner proto hides an outer one';
{
    my proto f(Int $x) { * }
    my multi f($x) { 'outer' }
    {
        my sub f($x) { 'inner' }
        is f('a'), 'inner', 'an inner sub hides an outer proto';
        is EVAL(q[f('a')]), 'inner', '... for an EVAL too';
    }
}
is EVAL(q[my $r = 'a'; my proto f(Int $x) { * }; my multi f($x) { 'default' }; f($r)]), 'default',
    'an untyped argument';

# A sub-signature is bound at run time.
{
    my proto g(|c(Int $x)) { * }
    my multi g(|c($)) { 'default' }
    is g(1), 'default', 'a proto sub-signature takes the call';
    throws-like { g('a') }, X::TypeCheck::Binding::Parameter, 'a proto sub-signature refuses it';
    my $s = 'a';
    dies-ok { g($s) }, '... and an untyped variable';
}
