use Test;

# A Failure a role is mixed into (`but`/`does`) is an instance of the mixin
# type `Failure+{R}`, which inherits from Failure: it stays undefined and
# false, `with` skips it, `.defined` marks it handled, and an unhandled one
# still throws when sunk (#20043).

plan 18;

role R { }
role U[\dim, \units] { method type { units } }

{
    my $m = "x".Int but R;
    is $m.^name, 'Failure+{R}', 'but on a Failure makes a Failure mixin type';
    ok $m ~~ Failure, 'the mixin type is a Failure';
    nok $m.defined, '.defined is False';
    ok $m.handled, '.defined marks it handled';
}

{
    my $m = "x".Int but R;
    nok defined($m), 'defined() is False';
    nok ?$m, 'it is false in Boolean context';
    is ($m // 'default'), 'default', '// falls back past it';
}

{
    my $m = "x".Int but R;
    my $seen = 'undefined';
    with $m { $seen = 'defined' }
    is $seen, 'undefined', 'with skips it';
    isa-ok $m.exception, X::Str::Numeric, '.exception is the Failure\'s';
}

{
    my $m = "x".Int but U[Any, Str];
    is $m.^name, 'Failure+{U[Any,Str]}', 'a parameterized role mixin';
    nok $m.defined, 'a parameterized role mixin is undefined too';
    is $m.type, Str, 'the role\'s method answers';
}

{
    my $m = ("x".Int but R) but U[Any, Str];
    nok $m.defined, 'a mixin of a mixin of a Failure is undefined';
}

{
    my $f = "x".Int;
    $f does R;
    nok $f.defined, 'does on a Failure keeps it undefined';
}

throws-like { my $m = "x".Int but R; $m.sink }, X::Str::Numeric,
    'sinking an unhandled Failure mixin throws its exception';

# A bare `X does R;` statement is not sunk; a parenthesized one is.
throws-like { my $f = "x".Int; ($f does R); 'lived' }, X::Str::Numeric,
    'a parenthesized does statement sinks the Failure';

# The shape CSS::Properties relies on: a coercer that fails on a value
# carrying a role leaves a Failure mixin, which a `with` must drop.
{
    my &coercer = -> Int() $num { $num };
    my $v = "xxx" but U[Any, Str];
    my $r = coercer($v) but U[Any, Str];
    my $kept = do with $r { 'kept' } else { 'dropped' };
    is $kept, 'dropped', 'a failed coercion wrapped in a role is dropped by with';
}

{
    my $m = "x".Int but R;
    my $r = try { $m.so; 'lived' };
    is $r, 'lived', '.so on a Failure mixin does not throw';
}
