use lib 't/lib';
use Test;

# A slang `routine-declarator`'s action runs before the package around it
# composes, and after the packages before it composed: each package's HOW
# collects exactly the routines declared in its own body, also when the
# packages are declared in blocks (#19948, Qwiratry's `mold` in a
# `transformer`). Checked against rakudo (RakuAST frontend).

use ComposeCollectSlang;
use ComposeCollectHOW;

plan 6;

collector First {
    collected alpha { 'a' }
}

{
    collector Second {
        collected beta { 'b' }
        collected gamma { 'c' }
    }
    is Second.HOW.collected.join(','), 'beta,gamma',
        'a package in a block collects only its own routines';
}

collector Third {
    collected delta { 'd' }
}

# An exported package composes when its body closes too.
collector Fourth is export {
    collected epsilon { 'e' }
}

collector Fifth {
    collected zeta { 'z' }
}

is First.HOW.collected.join(','), 'alpha', 'the first package collects its own routine';
is Third.HOW.collected.join(','), 'delta', 'a later package collects only its own';
is Third.delta, 'd', 'and the routine is installed';
is Fourth.HOW.collected.join(','), 'epsilon', 'an exported package collects its own routine';
is Fifth.HOW.collected.join(','), 'zeta', 'and the package after it its own';
