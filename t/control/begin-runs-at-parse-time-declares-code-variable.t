use v6;
use Test;

# ADR-18342 D5 / ADR-20166 (#20321): a bare `BEGIN my &f = EXPR` of the program
# runs at parse time and declares `&f` in the unit with the routine `EXPR`
# gave, so it holds back no later `BEGIN`. Every expectation is what rakudo
# prints.

plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGINs: their output precedes it only if they ran
# at parse time.
is run-code('BEGIN my &twice = sub ($x) { $x * 2 }; BEGIN say "later"; 1 +;'), "later\n",
    'a later BEGIN is not held back';

BEGIN my &twice = sub ($x) { $x * 2 };
is twice(21), 42, 'the unit calls the routine by its name';
is &twice(20), 40, '... and through the variable';

BEGIN my &shout = do { use Test; &pass };
is &shout.name, 'pass', 'a routine the BEGIN fetched from a module it used';
