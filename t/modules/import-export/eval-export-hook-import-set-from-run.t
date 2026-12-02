use Test;
use lib 't/lib';

# An EVAL'd unit's CHECK-time checks read a `sub EXPORT` hook module's import
# set from what its pre-run hook returned, not from the literal keys of the
# hook's source (#13441). The fixture's hook names `Opt` but returns it only
# when the `use` passes arguments. Checked against rakudo.
plan 5;

is EVAL(q[use EvalHookCondType <x>; sub f(Opt $x) { $x }; f(3)]), 3,
    'a type the hook returned constrains a parameter';
is EVAL(q[use EvalHookCondType <x>; Opt.^name]), 'Int', 'and is a term';

my @ran;
throws-like { EVAL q[use EvalHookCondType; @ran.push: 1; sub f(Opt $x) { }] },
    X::Parameter::InvalidType, 'a type the hook did not return is not a parameter type';
throws-like { EVAL q[use EvalHookCondType; @ran.push: 1; Opt] },
    X::Undeclared::Symbols, 'nor a term';
is @ran.elems, 0, 'both are rejected before the unit runs';
