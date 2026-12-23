use Test;

# X::Parameter::TypedSlurpy: a slurpy parameter may not carry an explicit type
# constraint (even Mu/Any). See roast/S06-signature/slurpy-params.t lines 267-273.

plan 14;

# positional single-star slurpy
throws-like 'sub f(Int *@a) { }', X::Parameter::TypedSlurpy, kind => 'positional',
    '*@ with type constraint';
throws-like 'sub f(Mu *@a) { }', X::Parameter::TypedSlurpy, kind => 'positional',
    'even Mu is rejected on a slurpy';
throws-like 'sub f(Cool *@a) { }', X::Parameter::TypedSlurpy, kind => 'positional',
    'Cool *@ with type constraint';

# named single-star slurpy
throws-like 'sub f(Int *%h) { }', X::Parameter::TypedSlurpy, kind => 'named',
    '*% with type constraint';

# the other slurpy markers
throws-like 'sub f(Int **@a) { }', X::Parameter::TypedSlurpy, kind => 'positional', '**@';
throws-like 'sub f(Int +@a) { }', X::Parameter::TypedSlurpy, kind => 'positional', '+@';
throws-like 'sub f(Int +%h) { }', X::Parameter::TypedSlurpy, kind => 'named', '+%';
throws-like '-> Int +@a { }', X::Parameter::TypedSlurpy, kind => 'positional', '+@ of a pointy block';

# untyped slurpies are fine
lives-ok { EVAL 'sub f(*@a) { }' }, 'untyped *@ ok';
lives-ok { EVAL 'sub f(*%h) { }' }, 'untyped *% ok';
lives-ok { EVAL 'sub f(**@a) { }' }, 'untyped **@ ok';
lives-ok { EVAL 'sub f(+@a) { }' }, 'untyped +@ ok';

# a type constraint on a non-slurpy positional is fine
lives-ok { EVAL 'sub f(Int $x, *@a) { }' }, 'typed required + untyped slurpy ok';

# implicit slurpy placeholders are not typed
{
    sub uses-args { @_ }
    is uses-args(1, 2, 3).elems, 3, 'implicit @_ slurpy is not rejected';
}
