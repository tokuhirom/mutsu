use Test;

# `start` is a statement prefix: no lexical `&start` or user `sub start`
# shadows it (#20441). `start(...)` with no space is a routine call.

plan 8;

{
    # Concurrent::File::Find's shape: a conditionally assigned `&start`.
    my &start = -> &c { "mine" } if False;
    isa-ok (start { 42 }), Promise, 'an undefined lexical &start does not take over the prefix';
    is await(start { 6 * 7 }), 42, 'and the prefix runs its block';
}

{
    my &start = -> &c { "mine" };
    isa-ok (start { 1 }), Promise, 'a defined lexical &start does not either';
}

{
    sub start(&c) { "mine" }
    isa-ok (start { 1 }), Promise, 'a user sub start does not take over the prefix';
    is (start 21 * 2).result, 42, 'the statement form of the prefix';
    is start(-> { 3 }), 'mine', 'start(...) calls the routine';
}

my $x = 0;
await start { $x = 5 };
is $x, 5, 'the prefix block writes an outer lexical';
is-deeply (await (start { $_ * 2 } for 1..3)), (2, 4, 6), 'one promise per loop iteration';
