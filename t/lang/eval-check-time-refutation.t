use Test;

# #19985: an EVAL'd unit's statically refuted call is the EVAL's compile
# error, as in rakudo: nothing in the string runs, the exception does
# X::Comp, and several refutations are one X::Comp::Group (its panic the
# last, its sorrows the ones before). Expectations are rakudo 2026.11's.

plan 10;

my @ran;

try EVAL q[@ran.push: 'ran'; sub f(Int $x) {}; f("hi")];
is-deeply @ran, [], 'nothing in the string runs';
is $!.^name, 'X::TypeCheck::Argument+{X::Comp}', 'the refutation does X::Comp';
is $!.message, 'Calling f(Str) will never work with declared signature (Int $x)',
    'with rakudo\'s message';

try EVAL q[@ran.push: 'ran'; sub g(:$x!) {}; g()];
is-deeply @ran, [], 'a missing required named is refuted before anything runs';
ok $! ~~ X::TypeCheck::Argument, '... as X::TypeCheck::Argument, not the binder\'s X::AdHoc';

try EVAL q[sub f(Int $x) {}; sub g(Int $y) {}; f("a"); g("b")];
is $!.^name, 'X::Comp::Group', 'several refutations are one group';
is $!.panic.message, 'Calling g(Str) will never work with declared signature (Int $y)',
    'its panic is the last';
is-deeply $!.sorrows.map(*.message).List,
    ('Calling f(Str) will never work with declared signature (Int $x)',),
    'its sorrows the ones before';

# A call that binds, or one left to the binder, still runs.
is EVAL(q[sub f(Int $x) { $x * 2 }; f(21)]), 42, 'a call that binds runs';
try EVAL q[@ran.push: 'ran'; sub h(Int:D $x) {}; h("a")];
is-deeply @ran, ['ran'], 'a :D parameter is left to the run-time binder';
