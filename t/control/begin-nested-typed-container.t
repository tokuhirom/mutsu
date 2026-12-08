use v6;
use Test;

# A BEGIN nested in a block or a routine reaches a typed array or hash of the
# scope around it (`my Str @a`, `my Int %h`) at parse time, as on rakudo: it
# starts as an empty `Array[Str]` / `Hash[Int]`, its stores are type-checked,
# and what the BEGIN leaves in it is its static value (ADR-20414).

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close) ~ ($proc.err.slurp(:close).contains('Type check failed') ?? "E\n" !! '')
}

is run-code('{ my Str @a; BEGIN say @a.of.raku }; 1 +;'),
    "Str\n", 'a nested BEGIN sees the typed array at parse time';

is run-code('{ my Str @a; BEGIN @a.push("x"); say @a; say @a.WHAT }'),
    "[x]\n(Array[Str])\n", 'what it pushes stays, and the array keeps its type';

is run-code('{ my Int %h; BEGIN { %h<a> = 1 }; say %h; say %h.WHAT }'),
    "\{a => 1}\n(Hash[Int])\n", 'a typed hash too';

is run-code('sub f { my Int @a; BEGIN @a.push(1); @a.push(2); say @a }; f; f'),
    "[1 2]\n[1 2 2]\n", 'every call shares the static array, as on rakudo';

is run-code('{ my Int @a; BEGIN @a.push("no") }; say "ran"'),
    "E\n", 'a push of the wrong type fails at parse time';

is run-code('{ my Int @a; BEGIN @a.push(1); BEGIN @a.push(2); say @a }'),
    "[1 2]\n", 'a later BEGIN of the scope starts from what an earlier one left';
