use Test;

# What a call that does not fit its signature says: the constraint of a subset,
# the calls rakudo's optimizer leaves to the binder, and the routine that a
# generic signature names.

plan 24;

sub message(&code) {
    try code;
    $! ?? $!.message !! '(lived)';
}

subset Even of Int where * %% 2;

class C {
    method unsigned(UInt $n) { 1 }
    method even(Even $n) { 1 }
    submethod own(Even $n) { 1 }
    method generic(::T $a, T() $b) { 1 }
}

is message({ C.unsigned(-2) }),
    q[Constraint type check failed in binding to parameter '$n'; expected UInt but got Int (-2)],
    'a method parameter typed by UInt fails its constraint';
is message({ C.unsigned("a") }),
    q[Type check failed in binding to parameter '$n'; expected UInt but got Str ("a")],
    '... and its type for a value that is no Int';
is message({ C.even(3) }),
    q[Constraint type check failed in binding to parameter '$n'; expected Even but got Int (3)],
    'a method parameter typed by a subset';
is message({ C.own(3) }),
    q[Constraint type check failed in binding to parameter '$n'; expected Even but got Int (3)],
    'a submethod parameter typed by a subset';

# A coercion is not judged ahead of the call, and neither is what follows it.
sub one(Int() $b) { 1 }
sub two(Int(Str) $b, $c) { 1 }
sub typed(Int() $b, Str $c) { 1 }
sub after(Int $c, Int() $b) { 1 }

is message({ one(1, 2, 3) }), 'Too many positionals passed; expected 1 argument but got 3',
    'too many arguments for a coercion';
is message({ two("1") }), 'Too few positionals passed; expected 2 arguments but got 1',
    'too few arguments after a coercion';
is message({ typed(1, 2) }),
    q[Type check failed in binding to parameter '$c'; expected Str but got Int (2)],
    'a wrong type after a coercion';
is message({ after(1) }), 'Too few positionals passed; expected 2 arguments but got 1',
    'a missing argument for a coercion';

# The parts of a capture.
sub capture(|cap(Int, Str)) { 1 }
sub open-capture(|cap(Int, Str, *%)) { 1 }
sub behind($x, |cap(Int, Str)) { 1 }
sub parts([Int, Str]) { 1 }

is message({ capture(41) }),
    q[Too few positionals passed to 'capture'; expected 2 arguments but got 1 in sub-signature or parameter cap],
    'a capture with too few parts';
is message({ open-capture(41) }),
    q[Too few positionals passed to 'open-capture'; expected 2 arguments but got 1 in sub-signature or parameter cap],
    '... and with a named slurpy';
is message({ capture(41, "a", 3) }),
    q[Too many positionals passed to 'capture'; expected 2 arguments but got 3 in sub-signature or parameter cap],
    'a capture with too many parts';
is message({ behind(41) }),
    q[Too few positionals passed to 'behind'; expected 2 arguments but got 0 in sub-signature or parameter cap],
    'a capture behind another parameter';
is message({ capture(41, 2) }),
    q[Type check failed in binding to parameter '<anon>'; expected Str but got Int (2)],
    'a nameless part of a capture';
is message({ parts([1, 2]) }),
    q[Type check failed in binding to parameter '<anon>'; expected Str but got Int (2)],
    'a nameless part of an array';

# A coercion to a type the signature captures.
sub generic(::T $a, T() $b) { 1 }
sub generic-named(::T $a, T() $b, Int :$c!) { 1 }
sub generic-optional(::T $a, T() $b, $c, $d?) { 1 }

is message({ generic(1) }), q[Too few positionals passed to 'generic'; expected 2 arguments but got 1],
    'a generic signature names its routine';
is message({ generic(1, 2, 3) }), q[Too many positionals passed to 'generic'; expected 2 arguments but got 3],
    '... for too many arguments';
is message({ generic-optional(1, 2) }),
    q[Too few positionals passed to 'generic-optional'; expected 3 or 4 arguments but got 2],
    '... with an optional parameter';
is message({ generic-named(1, 2) }), q[Required named argument 'c' not passed],
    '... for a named argument';
is message({ C.generic(1) }), q[Too few positionals passed to 'generic'; expected 3 arguments but got 2],
    '... for a method';

# A routine without parameters.
sub nothing() { 1 }
sub implicit { 1 }

is message({ nothing(|\(1, :a)) }), 'Too many positionals passed; expected 0 arguments but got 1',
    'the positionals are judged ahead of the named arguments';
is message({ implicit(name => 1) }), q[Unexpected named argument 'name' passed],
    'a named argument for a routine without parameters';
{
    try nothing(|(:a));
    like $!.backtrace.full, / 'sub nothing' /, 'the backtrace names the routine that refused';
}
{
    try implicit(name => 1);
    like $!.backtrace.full, / 'sub implicit' /, '... and one without a signature';
}
{
    try nothing(|(1, 2));
    like $!.backtrace.full, / 'sub nothing' /, '... for positionals';
}
