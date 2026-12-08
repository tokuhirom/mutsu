use Test;

# A code variable a bare BEGIN declares belongs to the unit's parse-time pad.
# A later BEGIN can call it before the rest of the unit is parsed.
plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('BEGIN my &twice = sub ($x) { $x * 2 }; BEGIN say twice(21); 1 +;'),
    "42\n", 'a bare call sees a code variable from an earlier BEGIN before a syntax error';
is run-code('BEGIN my &twice = sub ($x) { $x * 2 }; BEGIN say &twice(21); 1 +;'),
    "42\n", 'an explicit code-variable call sees the same parse-time value';
is run-code('BEGIN my (&twice, $n) = sub ($x) { $x * 2 }, 21; BEGIN say twice($n); 1 +;'),
    "42\n", 'a grouped declaration makes its code element callable later';
is run-code('my $factor; BEGIN $factor = 2; BEGIN my &multiply = sub ($x) { $x * $factor }; BEGIN say multiply(21); 1 +;'),
    "42\n", 'the code variable keeps its capture of the unit pad';
is run-code('BEGIN say later(21); BEGIN my &later = sub ($x) { $x * 2 }; 1 +;'),
    '', 'a later declaration is not visible to an earlier BEGIN';

BEGIN my &increment = sub ($x) { $x + 1 };
BEGIN my $answer = increment(41);
is $answer, 42, 'the unit receives the value computed by the later BEGIN';
