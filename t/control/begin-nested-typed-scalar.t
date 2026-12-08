use v6;
use Test;

# A BEGIN nested in a block or a routine reaches a typed scalar of the scope
# around it (`my Int $x`) at parse time, as on rakudo: it holds its type
# object, keeps its type constraint, and what the BEGIN leaves in it is its
# static value (ADR-20414). So the BEGIN runs before a later syntax error.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close) ~ ($proc.err.slurp(:close).contains('Type check failed') ?? "E\n" !! '')
}

is run-code('{ my Int $x; BEGIN say $x.raku }; 1 +;'),
    "Int\n", 'a nested BEGIN sees the typed scalar\'s type object at parse time';

is run-code('{ my Int $x; BEGIN { $x = 5 }; say $x; say $x.VAR.of.raku }'),
    "5\nInt\n", 'what it leaves is the static value, and the variable keeps its type';

is run-code('sub f { my Str $s; BEGIN { $s = "hi" }; say $s }; f; f'),
    "hi\nhi\n", 'a routine\'s typed scalar starts from what the BEGIN left on every call';

is run-code('{ my Int $x; BEGIN { $x = "no" } }; say "ran"'),
    "E\n", 'the BEGIN\'s store is type-checked against the constraint';

is run-code('{ my Int $x; BEGIN { $x = 1 }; BEGIN { $x++ }; say $x }'),
    "2\n", 'a later BEGIN of the scope starts from what an earlier one left';

is run-code('{ my Int $x = 3; BEGIN { $x = 5 }; say $x }'),
    "3\n", 'an initializer still runs at run time';
