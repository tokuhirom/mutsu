use v6;
use Test;
use lib 't/lib';
use BeginTimeRoutineTrait;

# rakudo applies every trait when the declaration is compiled. A routine trait
# imported from a module runs at BEGIN time, like one the unit declares, so a
# BEGIN or CHECK after the declaration sees it applied, and the mainline before
# the declaration does too (#20097).

plan 5;

is traits-ran().join(','), 'f,Logger,g', 'every imported trait ran before the mainline';

sub f() is recorded { }

my $at-begin = BEGIN traits-ran().join(',');
is $at-begin, 'f', 'a BEGIN after the declaration sees its trait applied';

my $at-check = CHECK traits-ran().join(',');
is $at-check, 'f,Logger,g', 'CHECK sees every trait applied';

class Logger {
    method Logger() is recorded { }
}

sub g() is recorded is noop { }

is traits-ran().join(','), 'f,Logger,g', 'no trait runs a second time';
is f(), Nil, 'the routine is still callable';
