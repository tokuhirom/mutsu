use Test;

# #20069: X::Undeclared::Symbols carries rakudo's attribute hashes for every
# name it reports: `unk_routines` (name => the line of its use), the
# suggestions under `routine_suggestion` for a name that reads as a routine
# and under `type_suggestion` for one that may be a type, and empty
# `unk_types` / `post_types`. Expectations are rakudo 2026.11's.

plan 12;

sub eval-error(Str:D $code) {
    try EVAL $code;
    $!
}

{
    my $e = eval-error 'Foo; zyzzyx()';
    is-deeply $e.unk_routines.keys.sort, ('Foo', 'zyzzyx'), 'unk_routines names every report';
    is-deeply $e.unk_routines<Foo>.List, (1,), '... with the line of its use';
    is $e.unk_types.elems, 0, 'unk_types is empty';
    is $e.post_types.elems, 0, 'post_types is empty';
    is-deeply $e.routine_suggestion.keys.List, ('zyzzyx',), 'a lowercase name has routine suggestions';
    is-deeply $e.type_suggestion.keys.List, ('Foo',), 'an uppercase name has type suggestions';
}

{
    my $e = eval-error 'sya(1)';
    is-deeply $e.unk_routines<sya>.List, (1,), 'one undeclared routine';
    is-deeply $e.routine_suggestion<sya>.List, ('say',), '... and its suggestion';
}

is-deeply eval-error("foo();\nfoo()").unk_routines<foo>.List, (2,), 'a name used twice: its last line';

{
    my $e = eval-error 'Ecxeption.new';
    is $e.routine_suggestion.elems, 0, 'a type-like name has no routine suggestion';
    ok $e.type_suggestion<Ecxeption>.grep('Exception'), '... but a type suggestion';
}

is eval-error("say 1;\nzyzzyx(); qqqzzz()").message,
    "Undeclared routines:\n    qqqzzz used at line 2\n    zyzzyx used at line 2\n",
    'the message is unchanged';
