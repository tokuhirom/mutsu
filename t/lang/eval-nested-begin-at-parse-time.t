use v6;
use Test;

# ADR-20414 (#20166): a BEGIN nested in a block, a routine or a class of an
# EVAL'd unit runs when the EVAL's parse reaches it, as a top-level one does.
# It reaches the variables of the scopes around it and the EVAL caller's
# lexicals. Every expectation is what rakudo prints.

plan 12;

my @log;
EVAL q[@log.push('a'); { BEGIN @log.push('nested') }; @log.push('b')];
is @log.join(','), 'nested,a,b', 'a nested BEGIN runs before the unit does';

@log = ();
try EVAL q[{ BEGIN @log.push('parse') }; 1 +;];
is @log.join(','), 'parse', 'it runs at parse time, before a later syntax error';

@log = ();
EVAL q[for 1, 2 { BEGIN @log.push('once') }];
is @log.join(','), 'once', 'a BEGIN in a loop body runs once';

@log = ();
EVAL q[class K { method m { BEGIN @log.push('in-method') } }];
is @log.join(','), 'in-method', 'a BEGIN in a method runs though the method never does';

is EVAL(q[{ my $y; BEGIN $y = 5; $y }]), 5, 'it writes a variable of its block';
is EVAL(q[{ my $y; BEGIN $y = 5; $y = 6; $y }]), 6, 'which stays assignable';
is EVAL(q[{ my $w = 7; BEGIN $w = 8; $w }]), 7, 'the declaration initializer runs later';
is EVAL(q[sub g { my $c; BEGIN $c = 2; $c++; $c }; g() ~ g()]), '33',
    'a routine variable starts from what the BEGIN left, on every call';
is EVAL(q[{ my @l; BEGIN @l.push(3); @l }]), [3], 'an array of its block';

my $outer = 10;
EVAL q[{ BEGIN $outer++ }];
is $outer, 11, 'it writes a lexical of the EVAL caller';

is EVAL(q[my $x = 1; { BEGIN $x = 4 }; $x]), 1,
    'a variable of the unit top level keeps its initializer';
is EVAL(q[my $z; sub f { BEGIN $z = 3 }; $z]), 3,
    'and a BEGIN in a routine sets its static value';

# vim: expandtab shiftwidth=4
