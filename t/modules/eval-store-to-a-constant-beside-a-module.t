use Test;
use lib $*PROGRAM.parent(2).add('lib');
use UnitWithConstant;

# A module that declares a constant must not make the constants of the program
# writable for an EVAL (#26150).

plan 12;

constant c = 4;
my \t = 6;


for X::Assignment::RO, 'c = 7',
    X::Assignment::RO, 'c += 7',
    X::Multi::NoMatch, 'c++',
    X::Assignment::RO, '-> { c = 7 }()',
    X::Assignment::RO, 'my sub g { c = 7 }; g()',
    X::Assignment::RO, 't = 7' -> $type, $code {
    try { EVAL $code };
    isa-ok $!, $type, $code;
}
try { EVAL 'c = 7' };
isa-ok $!, X::Assignment::RO, 'a store that a statement of the program makes';
is c, 4, 'the constant keeps its value';

my $x = 1;
my \to-var = $x;
EVAL 'to-var = 8';
is $x, 8, 'a term bound to a variable takes the store';

{
    my $seen = EVAL 'my \c = 9; c';
    is $seen, 9, 'the EVAL declares a term of the name';
    is c, 4, '... of its own';
}
is k-of-unit(), 3, 'the constant of the module';
