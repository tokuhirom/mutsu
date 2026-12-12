use v6;
use Test;

# A nested BEGIN sees a routine's typed `&` parameter as the parameterized
# Callable it is at BEGIN time (`Callable[Int]` for `Int &cb`), and runs at
# parse time (#20808, ADR-20414). A trailing syntax error shows that it ran
# before the parse finished.

plan 4;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('sub g(Int &cb) { BEGIN say &cb.raku }; 1 +;'), "Callable[Int]\n",
    'a typed & parameter at parse time';
is run-code('sub g(&cb) { BEGIN say &cb.raku }; 1 +;'), "Callable\n",
    'an untyped one is plain Callable';

my $b;
sub g(Str:D &cb) { BEGIN $b = &cb }
is $b.raku, 'Callable[Str:D]', 'a smiley is part of the parameterization';
ok $b ~~ Callable, 'it is a Callable';
