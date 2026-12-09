use v6;
use Test;

# A statement-form BEGIN after a `use` that imports a `proto infix:<div>`
# runs when the parser reaches it (ADR-20414), with the imported proto
# shadowing the core operator as it does for the unit's own code: a call no
# candidate takes is X::Multi::NoMatch, never the core answer (#20510). So it
# runs before a later syntax error is reported, as on rakudo.

plan 3;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

my $use = 'use lib "t/lib"; use ProtoInfixShadowsCore; ';

is run-code($use ~ 'BEGIN { try 42.2 div 9; say $!.^name }; 1 +;'),
    "X::Multi::NoMatch\n", 'a call no candidate takes does not fall back to the core operator';

is run-code($use ~ 'BEGIN say 42 div 9; 1 +;'),
    "33\n", 'the imported candidate answers at parse time';

is run-code($use ~ 'BEGIN say 42 div 9; say 7 div 2; { try 7.5 div 2; say $!.^name }'),
    "33\n5\nX::Multi::NoMatch\n", 'the unit\'s own code still sees the imported family';
