use Test;

# `await` refuses what is not a defined Awaitable (#23525).
plan 11;

sub refusal(&code) {
    try code();
    $!
}

{
    my $e = refusal { await 42 };
    isa-ok $e, X::AdHoc;
    does-ok $e, X::Await::Died;
    is $e.message, 'Can only specify Awaitable objects to await (got a Int)', 'an Int';
}
is refusal({ await (1, start 2) }).message,
    'Can only specify Awaitable objects to await (got a Int)', 'an Int in a list';
is refusal({ await "a", "b" }).message,
    'Can only specify Awaitable objects to await (got a Str)', 'several arguments';
is refusal({ await Any }).message,
    'Must specify a defined Awaitable to await (got an undefined Any)', 'Any';
is refusal({ await Promise }).message,
    'Must specify a defined Awaitable to await (got an undefined Promise)', 'a type object';
is refusal({ await (Promise, start 1) }).message,
    'Must specify a defined Awaitable to await (got an undefined Promise)', 'a type object in a list';
is refusal({ await |() }).message,
    'Must specify an Awaitable to await (got an empty list)', 'nothing at all';

is await(start 5), 5, 'a promise is awaited';
is-deeply await(start { 1 }, (start { 2 }, start { 3 })), (1, 2, 3), 'promises in nested lists';
